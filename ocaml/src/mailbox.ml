(* Kept in this browser (localStorage, by room): seen, the number of the
   last entry read; created, when the room was made (a room of the same
   name made again, after being stopped, is another); sv, the state vector
   of what the room has as far as this browser knows (client → clock); ds,
   a hash of the deletions of the project when the room last had them all
   (deletions do not show in state vectors). The room lacks something from
   here when the project is ahead of sv, or its deletions changed.

   The formats (the answers, the headers of entries, what is kept) are
   those of Mailbox_protocol.

   (A port of ui/mailbox.js.) *)

open Brr

module P = Mailbox_protocol

let v = Jstr.v
let guard = Fut_result.guard
let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok

let idle = 60000 (* a pause in the changes this long, then store *)
let pull_ms = 5 * 60000 (* read the room this often *)
let retry = 60000 (* after a refusal (429, 503) or no network *)
let compact_after = 40 (* entries since the snapshot that ask for a new one *)
let keepalive_max = 60000 (* bytes a request can send while the page closes *)

let subtle () = Brr_webcrypto.(Crypto.subtle Crypto.crypto)
let uint8 b = Tarray.of_buffer Tarray.Uint8 b
let bytes a = Tarray.to_bigarray1 a (* (to set them) *)

let unbase64url s =
  let s = Jstr.concat ~sep:(v "+") (Jstr.cuts ~sep:(v "-") s) in
  let s = Jstr.concat ~sep:(v "/") (Jstr.cuts ~sep:(v "_") s) in
  let bin = Base64.data_to_binary_jstr (Js_error.get (Base64.decode s)) in
  let n = Js.Str.length bin in
  let a = Tarray.create Tarray.Uint8 n in
  let b = bytes a in
  for i = 0 to n - 1 do Bigarray.Array1.set b i (Js.Str.code_at bin i) done;
  a
let base64url = Dropbox.base64url

(* Keys of the room, from the key of the link (HKDF-SHA256): token, AES key *)
let room_keys key : (Jstr.t * Brr_webcrypto.Crypto_key.t) Fut.or_error =
  let open Brr_webcrypto in
  let s = subtle () in
  let* base = Subtle_crypto.import_key s Crypto_key.Format.raw (`Buffer (Tarray.buffer (unbase64url key)))
      (Crypto_algo.v Crypto_algo.hkdf) ~extractable:false ~usages:Crypto_key.Usage.[ derive_bits; derive_key ] in
  let params info = Crypto_algo.Hkdf_params.v ~hash:Crypto_algo.sha_256 ~salt:(Tarray.Buffer.create 0)
      ~info:(Tarray.buffer (Js.encode (v info))) () in
  let* bits = Subtle_crypto.derive_bits s (params "texpresso mailbox token") base 256 in
  let token = base64url (uint8 bits) in
  let* aes = Subtle_crypto.derive_key s (params "texpresso mailbox key") base
      ~derived:(Crypto_algo.Aes_key_gen_params.v ~name:Crypto_algo.aes_gcm ~length:256 ())
      ~extractable:false ~usages:Crypto_key.Usage.[ encrypt; decrypt ] in
  ok (token, aes)

(* State vectors: client (as a string) → clock, and their Yjs encoding (v1:
   count, then client and clock, as var uints) *)
let encode_sv sv =
  let out = ref [] in
  let uint n =
    let n = ref n in
    while !n > 127. do
      out := (int_of_float (Float.rem !n 128.) lor 128) :: !out;
      n := Float.floor (!n /. 128.)
    done;
    out := int_of_float !n :: !out in
  uint (float (Js.Tbl.length sv));
  Js.Tbl.iter (fun client clock -> uint (Js.number client); uint clock) sv;
  let out = List.rev !out in
  let a = Tarray.create Tarray.Uint8 (List.length out) in
  let b = bytes a in
  List.iteri (fun i x -> Bigarray.Array1.set b i x) out;
  a

let key client = v (Js.num_str client)

(* The state vector of the document *)
let sv_of doc = List.map (fun (client, clock) -> key client, clock)
    (Yjs_update.decode_state_vector (Yjs_update.encode_state_vector doc))

(* What the room has, with an update it got: only the changes that follow
   those it has (an entry made against another room of that name, made
   again, may start further: the room has not the changes in between).
   (parseUpdateMeta: encodeStateVectorFromUpdate leaves out the clients
   whose changes in the update do not start at clock 0) *)
let merge_sv into update =
  List.iter (fun (client, start, clock) ->
      let key = key client in
      let have = Js.Tbl.find_opt into key in
      let have_n = Option.value have ~default:0. in
      (* (into[client] ?? 0) >= from.get(client) && !(into[client] >= clock) *)
      if have_n >= start && not (match have with Some h -> h >= clock | None -> false) then
        Js.Tbl.replace into key clock)
    (Yjs_update.update_meta update)

type t = {
  urls : Jstr.t list;
  mutable url : Jstr.t; (* where the room is *)
  storage_key : string;
  doc : Yjs_update.doc;
  user : unit -> P.user;
  author_of : float -> P.user option;
  peers : unit -> int;
  on_state : P.state option -> unit;
  on_away : P.user list -> (float * P.user) list -> unit;
  keys : (Jstr.t * Brr_webcrypto.Crypto_key.t) Fut.or_error;
  mutable state : P.state option;
  mutable timer : int option; (* flush *)
  mutable ops : unit Fut.t;
  mutable destroyed : bool;
  mutable local : P.local;
  mutable changes : int; (* updates not read from the room (see pull) *)
  origin : Yjs_update.origin; (* of the transactions of the updates read *)
  mutable poll : int option;
  mutable listeners : (unit -> unit) option; (* to stop listening *)
}

let state t = t.state

(* Forget what this browser knows of the room *)
let forget t =
  t.local <- P.fresh_local ();
  P.remove_local t.storage_key

(* (not once destroyed: a request still running would write over the state
   of the Mailbox that replaced this one) *)
let save t = if not t.destroyed then P.save_local t.storage_key t.local

(* One request at a time *)
let run t (op : unit -> unit Fut.or_error) : unit Fut.or_error =
  let next = Fut.bind t.ops (fun () -> if t.destroyed then ok () else guard op) in
  t.ops <- Fut.map (function Ok _ -> () | Error e -> Console.warn [ v "mailbox:"; e ]) next;
  next

let request ?(path = "") ?body ?(query = Jstr.empty) ?(keepalive = false) ?url t meth : P.reply Fut.or_error =
  let url = Option.value url ~default:t.url in
  let* token, _ = t.keys in
  let length = match body with Some b -> Tarray.length b | None -> 0 in
  Fut.map Result.ok
    (P.request ~url:(Jstr.concat [ url; v path; query ]) ~token ?body ~keepalive:(keepalive && length < keepalive_max) meth)

let set_state t state =
  let had = t.state in
  t.state <- state;
  (* Another room than the one read so far: none of it is known here *)
  (match Option.bind state P.created with
   | Some created when not (Option.equal Js.Str.equal (Some created) t.local.made) ->
     forget t;
     t.local.made <- Some created;
     save t
   | _ -> ());
  if Option.is_none state then begin
    Option.iter G.stop_timer t.timer;
    t.timer <- None;
    if t.local.seen <> 0. && not (Float.is_nan t.local.seen) then forget t
  end;
  if Option.is_some state || Option.is_some had then t.on_state state

(* An answer saying that the room is gone, or full: true when handled *)
let gone t r =
  let status = P.status r in
  if status = 404 || status = 403 then (set_state t None; true)
  else if status = 413 then (set_state t (Some (P.with_full t.state)); true)
  else false

(* Entries: IV, then the encryption of a version byte and the body: u32 n,
   n bytes of JSON header, the Yjs update. Version 2: the body compressed
   (deflate-raw), when it gains; 1: as is (pictures, PDFs…). Compressed
   before encrypted: encrypted bytes do not compress. *)

(* A u32, big-endian *)
let u32 bytes at =
  let b i = float (Js.byte bytes (at + i)) in
  ((b 0 *. 256. +. b 1) *. 256. +. b 2) *. 256. +. b 3

(* The header: who stores, and the users of the Yjs clients of the update
   known here (for authorship) *)
let seal t (update : Tarray.uint8) : Tarray.uint8 Fut.or_error =
  let own = Yjs_update.client_id t.doc in
  let authors = List.filter_map (fun (client, _, _) ->
      let user = if Float.equal client own then Some (t.user ()) else t.author_of client in
      match user with
      | Some u when not (Jstr.is_empty u.P.name) -> Some (client, u)
      | _ -> None)
      (Yjs_update.update_meta update) in
  let header = Js.encode (P.header_to_json (t.user ()) authors) in
  let hn = Tarray.length header and un = Tarray.length update in
  let body = Tarray.create Tarray.Uint8 (4 + hn + un) in
  List.iteri (fun i shift -> Bigarray.Array1.set (bytes body) i ((hn lsr shift) land 255)) [ 24; 16; 8; 0 ];
  Tarray.set_tarray body ~dst:4 header;
  Tarray.set_tarray body ~dst:(4 + hn) update;
  let* packed = Js_error.guard (fun () -> Compression_streams.(compress Deflate_raw) body) in
  let version = if Tarray.length packed < Tarray.length body then 2 else 1 in
  let body = if version = 2 then packed else body in
  let plain = Tarray.create Tarray.Uint8 (1 + Tarray.length body) in
  Bigarray.Array1.set (bytes plain) 0 version;
  Tarray.set_tarray plain ~dst:1 body;
  let open Brr_webcrypto in
  let iv = Tarray.create Tarray.Uint8 12 in
  Crypto.set_random_values Crypto.crypto iv;
  let* _, aes = t.keys in
  let* cipher = Subtle_crypto.encrypt (subtle ())
      (Aes_gcm.params ~iv) aes plain in
  let cipher = uint8 cipher in
  let entry = Tarray.create Tarray.Uint8 (12 + Tarray.length cipher) in
  Tarray.set_tarray entry ~dst:0 iv;
  Tarray.set_tarray entry ~dst:12 cipher;
  ok entry

let open_entry t (entry : Tarray.uint8) : (P.header * Tarray.uint8) Fut.or_error =
  let open Brr_webcrypto in
  let* _, aes = t.keys in
  let* plain = Subtle_crypto.decrypt (subtle ())
      (Aes_gcm.params ~iv:(Tarray.sub ~stop:12 entry))
      aes (Tarray.sub ~start:12 entry) in
  let plain = uint8 plain in
  let version = if Tarray.length plain > 0 then Js.byte plain 0 else -1 in
  if version <> 1 && version <> 2 then
    Fut.return (Error (Js_error.v (Jstr.append (v "entry version ")
                                    (if version < 0 then v "undefined" else v (string_of_int version)))))
  else begin
    let* body =
      let body = Tarray.sub ~start:1 plain in
      if version = 2 then Js_error.guard (fun () -> Compression_streams.(decompress Deflate_raw) body)
      else ok body in
    if Tarray.length body < 4 then Fut.return (Error (Js_error.v (v "Offset is outside the bounds of the DataView")))
    else begin
      let n = int_of_float (u32 body 0) in
      let header = P.header_of_json (Js.decode (Tarray.sub ~start:4 ~stop:(4 + n) body)) in
      ok (header, Tarray.sub ~start:(4 + n) body)
    end
  end

(* Requests *)

(* The room, in the first mailbox that has it: its state (200), or none
   has it (404), or one could not tell (another status) *)
let find t : P.reply Fut.or_error =
  let rec go unsure = function
    | url :: rest ->
      let* reply = request ~url t "GET" in
      let status = P.status reply in
      if status = 200 then begin t.url <- url; ok reply end
      else go (if status <> 404 && status <> 403 && Option.is_none unsure then Some reply else unsure) rest
    | [] ->
      match unsure with
      | Some r -> ok r (* where it was, as far as known *)
      | None -> t.url <- List.hd t.urls; ok (P.no_reply 404) in
  go None t.urls

(* A hash of the deletions of the project ('' for none) *)
let deletions t : Jstr.t Fut.or_error =
  let ds = Yjs_update.encode_state_as_update ~sv:(Yjs_update.encode_state_vector t.doc) t.doc in
  if Tarray.length ds = 2 && Js.byte ds 0 = 0 && Js.byte ds 1 = 0 then ok Jstr.empty (* no structs, no deletions *)
  else
    let open Brr_webcrypto in
    let* digest = Subtle_crypto.digest (subtle ()) (Crypto_algo.v Crypto_algo.sha_256) ds in
    ok (base64url (Tarray.sub ~stop:12 (uint8 digest)))

(* Whether the room lacks something from here *)
let lacks t : bool Fut.or_error =
  let sv = t.local.sv in
  let ahead = List.exists (fun (client, clock) ->
      not (match Js.Tbl.find_opt sv client with Some have -> have >= clock | None -> false))
      (sv_of t.doc) in
  if ahead then ok true
  else let* ds = deletions t in ok (not (Js.Str.equal ds t.local.ds))

let state_usable t = match t.state with Some s -> not (P.full s) | None -> false

(* Store after a delay (again from now), if alone then *)
let rec later t delay =
  Option.iter G.stop_timer t.timer;
  t.timer <- (if state_usable t then Some (G.set_timeout ~ms:delay (fun () -> ignore (flush ~alone:true t))) else None)

(* What the room lacks from here: changes made offline, or not stored
   before the tab closed, or received from others while together *)
and catch_up ?(keepalive = false) t : unit Fut.or_error =
  let* lacking = if state_usable t then lacks t else ok false in
  if not lacking then ok ()
  else begin
    let* ds = deletions t in
    let update = Yjs_update.encode_state_as_update ~sv:(encode_sv t.local.sv) t.doc in
    let* body = seal t update in
    if t.destroyed then ok () (* (what it knew may be outdated already) *)
    else begin
      let* reply = request ~path:"/log" ~body ~keepalive t "POST" in
      if P.status reply = 200 then begin
        merge_sv t.local.sv update;
        t.local.ds <- ds;
        let seq, state = P.stored reply in
        (match seq with Some seq when Float.equal seq (t.local.seen +. 1.) -> t.local.seen <- seq | _ -> ());
        save t;
        set_state t (Some state)
      end else if not (gone t reply) then later t retry; (* 429, 503, no network *)
      ok ()
    end
  end

(* Store now: alone, only if nobody else is online (they have the
   changes); closing, whoever is *)
and flush ?(alone = false) ?(closing = false) t : unit Fut.or_error =
  Option.iter G.stop_timer t.timer;
  t.timer <- None;
  if not (state_usable t) || (alone && t.peers () > 0) then Fut.map (fun () -> Ok ()) t.ops
  else run t (fun () -> catch_up ~keepalive:closing t)

let alone t = later t idle

let dropped seq err =
  Console.warn [ Jstr.concat [ v "mailbox: entry "; v (Js.num_str seq); v " dropped:" ]; err ]

let pull t : unit Fut.or_error =
  let* reply = request ~path:"/log" ~query:(Jstr.append (v "?after=") (v (Js.num_str t.local.seen))) t "GET" in
  if P.status reply <> 200 then (ignore (gone t reply); ok ())
  else begin
    (* The room had everything from here: it has the result too, unless the
       project changed meanwhile (its deletions would be taken for the
       room's) *)
    let changes = t.changes in
    let* lacking = lacks t in
    let clean = not lacking in
    let data = P.log reply in
    let users = Js.Tbl.create 8 and users_order = ref [] in
    let authors = ref [] in (* (a Map: client → user, in the order of insertion) *)
    let me = t.user () in
    let n = Tarray.length data in
    let add_user (user : P.user) =
      let key = Jstr.concat [ user.name; v "\n"; user.color ] in
      if not (Js.Tbl.mem users key) then users_order := key :: !users_order;
      Js.Tbl.replace users key user in
    let others (user : P.user option) = match user with
      | Some u -> not (Js.Str.equal u.name me.name) || not (Js.Str.equal u.color me.color)
      | None -> false in
    let rec entries at =
      if at + 8 > n || t.destroyed then ok ()
      else begin
        let seq = u32 data at and length = int_of_float (u32 data (at + 4)) in
        let entry = Tarray.sub ~start:(at + 8) ~stop:(Int.min n (at + 8 + length)) data in
        let at = at + 8 + length in
        Fut.bind (guard (fun () -> open_entry t entry)) (fun r ->
            guard (fun () ->
                (match r with
                 | Ok (header, update) ->
                   (match Js_error.catch (fun () ->
                        Yjs_update.apply_update t.doc update t.origin;
                        merge_sv t.local.sv update) with
                   | Ok () ->
                     (match header.authors with
                      | Some list ->
                        List.iter (fun (client, user) ->
                            if others (Some user) then begin
                              authors :=
                                if List.exists (fun (c, _) -> Float.equal c client) !authors
                                then List.map (fun (c, u) -> c, if Float.equal c client then user else u) !authors
                                else !authors @ [ client, user ];
                              add_user user
                            end)
                          list
                      | None -> if others header.by then Option.iter add_user header.by)
                   | Error err -> dropped seq err)
                 | Error err -> dropped seq err);
                t.local.seen <- seq;
                entries at))
      end in
    let* () = entries 0 in
    let* () =
      if clean then
        let* ds = deletions t in
        if t.changes = changes then t.local.ds <- ds;
        ok ()
      else ok () in
    save t;
    if Js.Tbl.length users > 0 then
      t.on_away (List.rev_map (fun k -> Js.Tbl.find users k) !users_order) !authors;
    ok ()
  end

(* Many entries since the last snapshot: one snapshot of the whole project
   instead, once they are all read here *)
let compact t : unit Fut.or_error =
  match t.state with
  | Some state when state_usable t && not (P.entries state <= float compact_after)
                    && (match P.last state with Some l -> Float.equal l t.local.seen | None -> false) ->
    (* The project has all the entries; and nothing more, else those who
       read them already would never read the rest, in the snapshot *)
    let changes = t.changes in
    let* lacking = lacks t in
    if lacking then ok ()
    else begin
      let update = Yjs_update.encode_state_as_update t.doc in
      if t.changes <> changes then ok ()
      else
        let* body = seal t update in
        if t.destroyed then ok ()
        else
          let* reply = request ~path:"/snapshot" ~body
              ~query:(Jstr.append (v "?upto=") (v (Js.num_str t.local.seen))) t "PUT" in
          if P.status reply = 200 then set_state t (Some (P.state reply)) else ignore (gone t reply);
          ok ()
    end
  | _ -> ok ()

let failure reply =
  let status = P.status reply in
  Fut.return (Error (Js_error.v (
      match P.error reply with
      | Some e -> e
      | None -> if status <> 0 then Jstr.append (v "HTTP ") (v (string_of_int status)) else v "no network")))

(* The room, then the entries not read, then what it lacks from here *)
let refresh t =
  run t (fun () ->
      let* reply = find t in
      let status = P.status reply in
      if status = 200 then begin
        set_state t (Some (P.state reply));
        let* () = pull t in
        let* () = if t.peers () = 0 then catch_up t else ok () in (* else they have it *)
        compact t
      end else begin
        if status = 404 || status = 403 then set_state t None;
        ok ()
      end)

let keep t =
  run t (fun () ->
      (* Where it is, else in the first mailbox *)
      let* found = find t in
      if P.status found <> 200 && P.status found <> 404 then failure found
      else
        let* reply = request t "PUT" in
        let status = P.status reply in
        if status <> 200 && status <> 201 then failure reply
        else begin
          if status = 201 then forget t; (* a new room: it has nothing *)
          set_state t (Some (P.state reply));
          let* () = pull t in
          catch_up t
        end)

let stop t =
  run t (fun () ->
      let* reply = request t "DELETE" in
      let status = P.status reply in
      if status <> 200 && status <> 404 then failure reply
      else (set_state t None; ok ()))

let create ?(origin = Yjs_update.origin ()) urls ~room ~key doc ~user ~author_of ~peers ~on_state ~on_away =
  let urls = List.map (fun u -> Jstr.append u room) urls in
  let storage_key = "texpresso.mailbox." ^ Jstr.to_string room in
  { urls; url = List.hd urls; storage_key; doc; user; author_of; peers;
    on_state; on_away; keys = guard (fun () -> room_keys key);
    state = None; timer = None; ops = Fut.return (); destroyed = false; local = P.load_local storage_key;
    changes = 0; origin; poll = None; listeners = None }

let start t =
  (* The project lacks some of what was read (the page closed before
     IndexedDB stored it): read it all again *)
  let mine = Js.Tbl.create 16 in
  List.iter (fun (client, clock) -> Js.Tbl.replace mine client clock) (sv_of t.doc);
  let lacking = Js.Tbl.fold (fun client clock acc ->
      acc || Option.value (Js.Tbl.find_opt mine client) ~default:0. < clock) t.local.sv false in
  if lacking then forget t;
  if Option.is_none t.listeners then begin
    let on_update = Yjs_update.on_update t.doc (fun origin ->
        if not (Yjs_update.same_origin origin t.origin) then begin
          t.changes <- t.changes + 1;
          later t idle
        end) in
    let refresh () = ignore (refresh t) in
    let window = Window.as_target G.window in
    let keys = [
      Ev.listen Ev.visibilitychange (fun _ ->
          if Js.Str.equal (Document.visibility_state G.document) Document.Visibility_state.hidden
          then ignore (flush ~closing:true t)
          else refresh ())
        (Document.as_target G.document);
      Ev.listen (Ev.Type.void (v "online")) (fun _ -> refresh ()) window;
      Ev.listen (Ev.Type.void (v "pagehide")) (fun _ -> ignore (flush ~closing:true t)) window ] in
    t.listeners <- Some (fun () -> Yjs_update.off_update t.doc on_update; List.iter Ev.unlisten keys)
  end;
  t.poll <- Some (G.set_interval ~ms:pull_ms (fun () -> ignore (refresh t)));
  refresh t

let destroy t =
  t.destroyed <- true;
  Option.iter G.stop_timer t.timer;
  Option.iter G.stop_timer t.poll;
  Option.iter (fun stop -> stop ()) t.listeners;
  t.listeners <- None

let api : t P.api = {
  create = (fun urls ~room ~key doc ~origin -> create ~origin urls ~room ~key doc);
  start; destroy; alone; refresh; keep; stop; forget;
  flush = (fun ~alone ~closing t -> flush ~alone ~closing t);
  get_state = state; url = (fun t -> t.url); get_local = (fun t -> t.local) }
