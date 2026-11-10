(* The mailbox of a shared project (deploy/MAILBOX.md): when its room is
   kept, the changes are also stored on the server, encrypted, and those
   made by others while this browser was away are read from there.

   While others are online, they have the changes: nothing is stored. The
   browser left alone stores what the room lacks, its own changes and
   those of the others it got, as one entry: after a pause (idle), and when
   the tab is hidden or closes, then whoever is online (everyone may be
   leaving at once; storing twice is harmless).

     let t = Mailbox.create urls share doc ~user ~author_of ~peers ~on_state ~on_away
     start t            reads the room, then keeps up with it
     keep t             makes the room: the changes are kept from now
     stop t             deletes it, for everyone
     t.state            the room ({ expires, size, limits, … }), or null
     alone t            the others left: store after a pause
     flush t            stores what the room lacks now
     destroy t

   urls: the mailboxes, the one of new rooms first, then those draining
   (moved from: their rooms are still used until they expire). The room is
   looked for in each, in order; only when none has it is it made in the
   first.

   user () → { name, color }, who stores; author_of client → the user of a
   Yjs client, if known (sent for authorship); peers () → how many others
   are online; on_state state when the room is made, read, full
   (state.full) or gone (null); on_away users authors when changes of
   others were read: their users, and the user of Yjs clients (Map).

   Kept in this browser (localStorage, by room): seen, the number of the
   last entry read; created, when the room was made (a room of the same
   name made again, after being stopped, is another); sv, the state vector
   of what the room has as far as this browser knows (client → clock); ds,
   a hash of the deletions of the project when the room last had them all
   (deletions do not show in state vectors). The room lacks something from
   here when the project is ahead of sv, or its deletions changed.

   The Yjs document, the states of the room, the users and what this
   browser keeps (JSON) are values of JavaScript.

   (A port of ui/mailbox.js.) *)

open Brr

let v = Jstr.v
let guard = Sync.guard
let ( let* ) = Sync.( let* )
let ok = Sync.ok
let await_js = Sync.await_js

let idle = 60000 (* a pause in the changes this long, then store *)
let pull_ms = 5 * 60000 (* read the room this often *)
let retry = 60000 (* after a refusal (429, 503) or no network *)
let compact_after = 40 (* entries since the snapshot that ask for a new one *)
let keepalive_max = 60000 (* bytes a request can send while the page closes *)

let y () = Cm.get "Y"
let subtle () = Jv.get (Jv.get Jv.global "crypto") "subtle"
let uint8 b = Jv.new' (Jv.get Jv.global "Uint8Array") [| b |]

let unbase64url s =
  let s = Jstr.concat ~sep:(v "+") (Jstr.cuts ~sep:(v "-") s) in
  let s = Jstr.concat ~sep:(v "/") (Jstr.cuts ~sep:(v "_") s) in
  let bin = Jv.to_jstr (Jv.apply (Jv.get Jv.global "atob") [| Jv.of_jstr s |]) in
  let n = Js.Str.length bin in
  let a = Tarray.create Tarray.Uint8 n in
  for i = 0 to n - 1 do Jv.Jarray.set (Tarray.to_jv a) i (Jv.of_int (Js.Str.code_at bin i)) done;
  a
let base64url = Dropbox.base64url

(* Keys of the room, from the key of the link (HKDF-SHA256): token, AES key *)
let room_keys key : (Jstr.t * Jv.t) Fut.or_error =
  let* base = await_js (Jv.call (subtle ()) "importKey"
                          [| Jv.of_string "raw"; Tarray.to_jv (unbase64url key); Jv.of_string "HKDF"; Jv.false';
                             Jv.of_list Jv.of_string [ "deriveBits"; "deriveKey" ] |]) in
  let params info = Jv.obj [| "name", Jv.of_string "HKDF"; "hash", Jv.of_string "SHA-256";
                              "salt", Tarray.to_jv (Tarray.create Tarray.Uint8 0);
                              "info", Tarray.to_jv (Js.encode (v info)) |] in
  let* bits = await_js (Jv.call (subtle ()) "deriveBits" [| params "texpresso mailbox token"; base; Jv.of_int 256 |]) in
  let token = base64url (Tarray.of_jv (uint8 bits)) in
  let* aes = await_js (Jv.call (subtle ()) "deriveKey"
                         [| params "texpresso mailbox key"; base; Jv.obj [| "name", Jv.of_string "AES-GCM"; "length", Jv.of_int 256 |];
                            Jv.false'; Jv.of_list Jv.of_string [ "encrypt"; "decrypt" ] |]) in
  ok (token, aes)

(* Bytes through a (de)compression stream *)
let squeeze (bytes : Tarray.uint8) stream : Tarray.uint8 Fut.or_error =
  let blob = Jv.new' (Jv.get Jv.global "Blob") [| Jv.of_list Tarray.to_jv [ bytes ] |] in
  let out = Jv.new' (Jv.get Jv.global "Response") [| Jv.call (Jv.call blob "stream" [||]) "pipeThrough" [| stream |] |] in
  let* buffer = await_js (Jv.call out "arrayBuffer" [||]) in
  ok (Tarray.of_jv (uint8 buffer))

(* State vectors: { client: clock }, and their Yjs encoding (v1: count,
   then client and clock, as var uints) *)
let encode_sv sv =
  let out = ref [] in
  let uint n =
    let n = ref n in
    while !n > 127. do
      out := (int_of_float (Float.rem !n 128.) lor 128) :: !out;
      n := Float.floor (!n /. 128.)
    done;
    out := int_of_float !n :: !out in
  let entries = Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Object") "entries" [| sv |]) in
  uint (float (List.length entries));
  List.iter (fun e ->
      uint (Jv.to_float (Jv.apply (Jv.get Jv.global "Number") [| Jv.Jarray.get e 0 |]));
      uint (Jv.to_float (Jv.Jarray.get e 1)))
    entries;
  let bytes = List.rev !out in
  let a = Tarray.create Tarray.Uint8 (List.length bytes) in
  List.iteri (fun i b -> Jv.Jarray.set (Tarray.to_jv a) i (Jv.of_int b)) bytes;
  a

let sv_of encoded =
  Jv.call (Jv.get Jv.global "Object") "fromEntries" [| Jv.call (y ()) "decodeStateVector" [| encoded |] |]

(* What the room has, with an update it got: only the changes that follow
   those it has (an entry made against another room of that name, made
   again, may start further: the room has not the changes in between).
   (parseUpdateMeta: encodeStateVectorFromUpdate leaves out the clients
   whose changes in the update do not start at clock 0) *)
let merge_sv into update =
  let meta = Jv.call (y ()) "parseUpdateMeta" [| update |] in
  let from = Jv.get meta "from" in
  List.iter (fun e ->
      let client = Jv.Jarray.get e 0 and clock = Jv.Jarray.get e 1 in
      let key = Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| client |]) in
      let have = Jv.get' into key in
      let have_n = if Jv.is_none have then 0. else Jv.to_float have in
      let start = Jv.call from "get" [| client |] in
      (* (into[client] ?? 0) >= from.get(client) && !(into[client] >= clock) *)
      if have_n >= Jv.to_float start && not (not (Jv.is_none have) && Jv.to_float have >= Jv.to_float clock) then
        Jv.set' into key clock)
    (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.get meta "to" |]))

type reply = { status : int; headers : Jv.t; data : Jv.t }

type t = {
  urls : Jstr.t list;
  mutable url : Jstr.t; (* where the room is *)
  storage_key : string;
  doc : Jv.t;
  user : unit -> Jv.t;
  author_of : Jv.t -> Jv.t;
  peers : unit -> int;
  on_state : Jv.t -> unit;
  on_away : Jv.t list -> Jv.t -> unit;
  keys : (Jstr.t * Jv.t) Fut.or_error;
  mutable state : Jv.t; (* null: none *)
  mutable timer : int option; (* flush *)
  mutable ops : unit Fut.t;
  mutable destroyed : bool;
  mutable local : Jv.t; (* { seen, created, sv, ds } *)
  mutable changes : int; (* updates not read from the room (see pull) *)
  mutable origin : Jv.t; (* the transactions of the updates read (the object of JavaScript) *)
  mutable poll : int;
  mutable on_update : Jv.t;
  mutable on_visible : Jv.t;
  mutable on_online : Jv.t;
  mutable on_hide : Jv.t;
}

let fresh_local () = Jv.obj [| "seen", Jv.of_int 0; "created", Jv.null; "sv", Jv.obj [||]; "ds", Jv.of_string "" |]
let seen t = Jv.to_float (Jv.get t.local "seen")

(* Forget what this browser knows of the room *)
let forget t =
  t.local <- fresh_local ();
  try ignore (Jv.call (Dom.storage ()) "removeItem" [| Jv.of_string t.storage_key |]) with Jv.Error _ -> ()

(* (not once destroyed: a request still running would write over the state
   of the Mailbox that replaced this one) *)
let save t = if not t.destroyed then Dom.save t.storage_key t.local

(* One request at a time *)
let run t (op : unit -> Jv.t Fut.or_error) : Jv.t Fut.or_error =
  let next = Fut.bind t.ops (fun () -> if t.destroyed then ok Jv.null else guard op) in
  t.ops <- Fut.map (function Ok _ -> () | Error e -> Console.warn [ v "mailbox:"; Jv.of_error e ]) next;
  next

let request ?(path = "") ?body ?(query = Jstr.empty) ?(keepalive = false) ?url t meth : reply Fut.or_error =
  let url = Option.value url ~default:t.url in
  let* token, _ = t.keys in
  Fut.map (function Ok r -> Ok r | Error _ -> Ok { status = 0; headers = Jv.undefined; data = Jv.obj [||] }) (* no network *)
    (guard (fun () ->
         let length = match body with Some b -> Tarray.length b | None -> 0 in
         let headers = Jv.obj (Array.append [| "Authorization", Jv.of_jstr (Jstr.append (v "Bearer ") token) |]
                                 (if body <> None then [| "Content-Type", Jv.of_string "application/octet-stream" |] else [||])) in
         let* resp = await_js (Jv.apply (Jv.get Jv.global "fetch") [|
             Jv.of_jstr (Jstr.concat [ url; v path; query ]);
             Jv.obj [| "method", Jv.of_string meth; "body", (match body with Some b -> Tarray.to_jv b | None -> Jv.undefined);
                       "keepalive", Jv.of_bool (keepalive && length < keepalive_max); "cache", Jv.of_string "no-store";
                       "headers", headers |] |]) in
         let headers = Jv.get resp "headers" in
         let ctype = Jv.call headers "get" [| Jv.of_string "Content-Type" |] in
         let binary = not (Jv.is_none ctype) && Jstr.starts_with ~prefix:(v "application/octet-stream") (Jv.to_jstr ctype) in
         let* data =
           if binary then let* b = await_js (Jv.call resp "arrayBuffer" [||]) in ok (uint8 b)
           else Fut.map (function Ok d -> Ok d | Error _ -> Ok (Jv.obj [||])) (guard (fun () -> await_js (Jv.call resp "json" [||]))) in
         ok { status = Jv.to_int (Jv.get resp "status"); headers; data }))

let set_state t state =
  let had = t.state in
  t.state <- state;
  (* Another room than the one read so far: none of it is known here *)
  let created = if Jv.is_none state then Jv.undefined else Jv.get state "created" in
  if Js.truthy created && not (Jv.strict_equal created (Jv.get t.local "created")) then begin
    forget t;
    Jv.set t.local "created" created;
    save t
  end;
  if Jv.is_none state then begin
    Option.iter G.stop_timer t.timer;
    t.timer <- None;
    if Js.truthy (Jv.get t.local "seen") then forget t
  end;
  if Js.truthy state || Js.truthy had then t.on_state state

(* An answer saying that the room is gone, or full: true when handled *)
let gone t r =
  if r.status = 404 || r.status = 403 then (set_state t Jv.null; true)
  else if r.status = 413 then (set_state t (Js.merge t.state (Jv.obj [| "full", Jv.true' |])); true)
  else false

(* Entries: IV, then the encryption of a version byte and the body: u32 n,
   n bytes of JSON header, the Yjs update. Version 2: the body compressed
   (deflate-raw), when it gains; 1: as is (pictures, PDFs…). Compressed
   before encrypted: encrypted bytes do not compress. *)

(* The header: who stores, and the users of the Yjs clients of the update
   known here (for authorship) *)
let seal t (update : Jv.t) : Tarray.uint8 Fut.or_error =
  let authors = Jv.obj [||] in
  let clients = Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from"
                                     [| Jv.call (Jv.get (Jv.call (y ()) "parseUpdateMeta" [| update |]) "to") "keys" [||] |]) in
  List.iter (fun client ->
      let user = if Jv.strict_equal client (Jv.get t.doc "clientID") then t.user () else t.author_of client in
      if not (Jv.is_none user) && Js.truthy (Jv.get user "name") then
        Jv.set' authors (Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| client |]))
          (Jv.obj [| "name", Jv.get user "name"; "color", Jv.get user "color" |]))
    clients;
  let header = Js.encode (Jv.to_jstr (Jv.call Dom.json "stringify" [| Jv.obj [| "user", t.user (); "authors", authors |] |])) in
  let update = Tarray.of_jv update in
  let hn = Tarray.length header and un = Tarray.length update in
  let body = Tarray.create Tarray.Uint8 (4 + hn + un) in
  ignore (Jv.call (Jv.new' (Jv.get Jv.global "DataView") [| Jv.get (Tarray.to_jv body) "buffer" |]) "setUint32"
            [| Jv.of_int 0; Jv.of_int hn |]);
  Tarray.set_tarray body ~dst:4 header;
  Tarray.set_tarray body ~dst:(4 + hn) update;
  let* packed = squeeze body (Jv.new' (Jv.get Jv.global "CompressionStream") [| Jv.of_string "deflate-raw" |]) in
  let version = if Tarray.length packed < Tarray.length body then 2 else 1 in
  let body = if version = 2 then packed else body in
  let plain = Tarray.create Tarray.Uint8 (1 + Tarray.length body) in
  Jv.Jarray.set (Tarray.to_jv plain) 0 (Jv.of_int version);
  Tarray.set_tarray plain ~dst:1 body;
  let iv = Tarray.of_jv (Jv.call (Jv.get Jv.global "crypto") "getRandomValues" [| Tarray.to_jv (Tarray.create Tarray.Uint8 12) |]) in
  let* _, aes = t.keys in
  let* cipher = await_js (Jv.call (subtle ()) "encrypt"
                            [| Jv.obj [| "name", Jv.of_string "AES-GCM"; "iv", Tarray.to_jv iv |]; aes; Tarray.to_jv plain |]) in
  let cipher = Tarray.of_jv (uint8 cipher) in
  let entry = Tarray.create Tarray.Uint8 (12 + Tarray.length cipher) in
  Tarray.set_tarray entry ~dst:0 iv;
  Tarray.set_tarray entry ~dst:12 cipher;
  ok entry

let open_entry t (entry : Tarray.uint8) : (Jv.t * Jv.t) Fut.or_error =
  let* _, aes = t.keys in
  let* plain = await_js (Jv.call (subtle ()) "decrypt"
                           [| Jv.obj [| "name", Jv.of_string "AES-GCM"; "iv", Tarray.to_jv (Tarray.sub ~stop:12 entry) |]; aes;
                              Tarray.to_jv (Tarray.sub ~start:12 entry) |]) in
  let plain = Tarray.of_jv (uint8 plain) in
  let version = Js.byte plain 0 in
  if version <> 1 && version <> 2 then
    Fut.return (Error (Jv.Error.v (Jstr.append (v "entry version ") (Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| Jv.Jarray.get (Tarray.to_jv plain) 0 |])))))
  else begin
    let* body =
      let body = Tarray.sub ~start:1 plain in
      if version = 2 then squeeze body (Jv.new' (Jv.get Jv.global "DecompressionStream") [| Jv.of_string "deflate-raw" |])
      else ok body in
    let b = Tarray.to_jv body in
    let n = Jv.to_int (Jv.call (Jv.new' (Jv.get Jv.global "DataView") [| Jv.get b "buffer"; Jv.get b "byteOffset" |]) "getUint32" [| Jv.of_int 0 |]) in
    let header = Jv.call Dom.json "parse" [| Jv.of_jstr (Js.decode (Tarray.sub ~start:4 ~stop:(4 + n) body)) |] in
    ok (header, Tarray.to_jv (Tarray.sub ~start:(4 + n) body))
  end

(* Requests *)

(* The room, in the first mailbox that has it: its state (200), or none
   has it (404), or one could not tell (another status) *)
let find t : reply Fut.or_error =
  let rec go unsure = function
    | url :: rest ->
      let* reply = request ~url t "GET" in
      if reply.status = 200 then begin t.url <- url; ok reply end
      else go (if reply.status <> 404 && reply.status <> 403 && unsure = None then Some reply else unsure) rest
    | [] ->
      match unsure with
      | Some r -> ok r (* where it was, as far as known *)
      | None -> t.url <- List.hd t.urls; ok { status = 404; headers = Jv.undefined; data = Jv.obj [||] } in
  go None t.urls

(* A hash of the deletions of the project ('' for none) *)
let deletions t : Jstr.t Fut.or_error =
  let ds = Tarray.of_jv (Jv.call (y ()) "encodeStateAsUpdate" [| t.doc; Jv.call (y ()) "encodeStateVector" [| t.doc |] |]) in
  if Tarray.length ds = 2 && Js.byte ds 0 = 0 && Js.byte ds 1 = 0 then ok Jstr.empty (* no structs, no deletions *)
  else
    let* digest = await_js (Jv.call (subtle ()) "digest" [| Jv.of_string "SHA-256"; Tarray.to_jv ds |]) in
    ok (base64url (Tarray.sub ~stop:12 (Tarray.of_jv (uint8 digest))))

(* Whether the room lacks something from here *)
let lacks t : bool Fut.or_error =
  let mine = sv_of (Jv.call (y ()) "encodeStateVector" [| t.doc |]) in
  let sv = Jv.get t.local "sv" in
  let ahead = List.exists (fun e ->
      let have = Jv.get' sv (Jv.to_jstr (Jv.Jarray.get e 0)) in
      not (not (Jv.is_none have) && Jv.to_float have >= Jv.to_float (Jv.Jarray.get e 1)))
      (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Object") "entries" [| mine |])) in
  if ahead then ok true
  else let* ds = deletions t in ok (not (Jv.strict_equal (Jv.of_jstr ds) (Jv.get t.local "ds")))

let state_usable t = Js.truthy t.state && not (Js.truthy (Jv.get t.state "full"))

(* Store after a delay (again from now), if alone then *)
let rec later t delay =
  Option.iter G.stop_timer t.timer;
  t.timer <- (if state_usable t then Some (G.set_timeout ~ms:delay (fun () -> ignore (flush ~alone:true t))) else None)

(* What the room lacks from here: changes made offline, or not stored
   before the tab closed, or received from others while together *)
and catch_up ?(keepalive = false) t : Jv.t Fut.or_error =
  let* lacking = if state_usable t then lacks t else ok false in
  if not lacking then ok Jv.undefined
  else begin
    let* ds = deletions t in
    let update = Jv.call (y ()) "encodeStateAsUpdate" [| t.doc; Tarray.to_jv (encode_sv (Jv.get t.local "sv")) |] in
    let* body = seal t update in
    if t.destroyed then ok Jv.undefined (* (what it knew may be outdated already) *)
    else begin
      let* reply = request ~path:"/log" ~body ~keepalive t "POST" in
      if reply.status = 200 then begin
        merge_sv (Jv.get t.local "sv") update;
        Jv.set t.local "ds" (Jv.of_jstr ds);
        let seq = Jv.get reply.data "seq" in
        if Jv.strict_equal seq (Jv.of_float (seen t +. 1.)) then Jv.set t.local "seen" seq;
        save t;
        let state = Js.merge reply.data (Jv.obj [||]) in
        ignore (Jv.call (Jv.get Jv.global "Reflect") "deleteProperty" [| state; Jv.of_string "seq" |]);
        set_state t state
      end else if not (gone t reply) then later t retry; (* 429, 503, no network *)
      ok Jv.undefined
    end
  end

(* Store now: alone, only if nobody else is online (they have the
   changes); closing, whoever is *)
and flush ?(alone = false) ?(closing = false) t : Jv.t Fut.or_error =
  Option.iter G.stop_timer t.timer;
  t.timer <- None;
  if not (state_usable t) || (alone && t.peers () > 0) then Fut.map (fun () -> Ok Jv.undefined) t.ops
  else run t (fun () -> catch_up ~keepalive:closing t)

let alone t = later t idle

let pull t : Jv.t Fut.or_error =
  let* reply = request ~path:"/log" ~query:(Jstr.append (v "?after=") (Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| Jv.get t.local "seen" |]))) t "GET" in
  if reply.status <> 200 then ok (Jv.of_bool (gone t reply))
  else begin
    (* The room had everything from here: it has the result too, unless the
       project changed meanwhile (its deletions would be taken for the
       room's) *)
    let changes = t.changes in
    let* lacking = lacks t in
    let clean = not lacking in
    let data = Tarray.of_jv reply.data in
    let d = Tarray.to_jv data in
    let view = Jv.new' (Jv.get Jv.global "DataView") [| Jv.get d "buffer"; Jv.get d "byteOffset"; Jv.get d "byteLength" |] in
    let u32 at = Jv.to_float (Jv.call view "getUint32" [| Jv.of_int at |]) in
    let users = Js.Tbl.create 8 and users_order = ref [] in
    let authors = Jv.new' (Jv.get Jv.global "Map") [||] in
    let me = t.user () in
    let n = Tarray.length data in
    let add_user user =
      let key = Jstr.concat [ Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| Jv.get user "name" |]); v "\n";
                              Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| Jv.get user "color" |]) ] in
      if not (Js.Tbl.mem users key) then users_order := key :: !users_order;
      Js.Tbl.replace users key user in
    let others user =
      not (Jv.is_none user) && Js.truthy (Jv.get user "name")
      && (not (Jv.strict_equal (Jv.get user "name") (Jv.get me "name")) || not (Jv.strict_equal (Jv.get user "color") (Jv.get me "color"))) in
    let rec entries at =
      if at + 8 > n || t.destroyed then ok ()
      else begin
        let seq = u32 at and length = int_of_float (u32 (at + 4)) in
        let entry = Tarray.sub ~start:(at + 8) ~stop:(min n (at + 8 + length)) data in
        let at = at + 8 + length in
        Fut.bind (guard (fun () -> open_entry t entry)) (fun r ->
            guard (fun () ->
                (match r with
                 | Ok (header, update) ->
                   (try
                      ignore (Jv.call (y ()) "applyUpdate" [| t.doc; update; t.origin |]);
                      merge_sv (Jv.get t.local "sv") update;
                      let header_authors = Jv.get header "authors" in
                      List.iter (fun e ->
                          let user = Jv.Jarray.get e 1 in
                          if others user then begin
                            ignore (Jv.call authors "set" [| Jv.apply (Jv.get Jv.global "Number") [| Jv.Jarray.get e 0 |]; user |]);
                            add_user user
                          end)
                        (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Object") "entries"
                                              [| if Jv.is_none header_authors then Jv.obj [||] else header_authors |]));
                      if not (Js.truthy header_authors) && others (Jv.get header "user") then add_user (Jv.get header "user")
                    with Jv.Error err ->
                      Console.warn [ Jstr.concat [ v "mailbox: entry "; Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| Jv.of_float seq |]); v " dropped:" ];
                                     Jv.of_error err ])
                 | Error err ->
                   Console.warn [ Jstr.concat [ v "mailbox: entry "; Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| Jv.of_float seq |]); v " dropped:" ];
                                  Jv.of_error err ]);
                Jv.set t.local "seen" (Jv.of_float seq);
                entries at))
      end in
    let* () = entries 0 in
    let* () =
      if clean then
        let* ds = deletions t in
        if t.changes = changes then Jv.set t.local "ds" (Jv.of_jstr ds);
        ok ()
      else ok () in
    save t;
    if Js.Tbl.length users > 0 then
      t.on_away (List.rev_map (fun k -> Js.Tbl.find users k) !users_order) authors;
    ok Jv.undefined
  end

(* Many entries since the last snapshot: one snapshot of the whole project
   instead, once they are all read here *)
let compact t : unit Fut.or_error =
  let state = t.state in
  if not (state_usable t) || Jv.to_float (Jv.get state "entries") <= float compact_after
     || not (Jv.strict_equal (Jv.get t.local "seen") (Jv.get state "last")) then ok ()
  else begin
    (* The project has all the entries; and nothing more, else those who
       read them already would never read the rest, in the snapshot *)
    let changes = t.changes in
    let* lacking = lacks t in
    if lacking then ok ()
    else begin
      let update = Jv.call (y ()) "encodeStateAsUpdate" [| t.doc |] in
      if t.changes <> changes then ok ()
      else
        let* body = seal t update in
        if t.destroyed then ok ()
        else
          let* reply = request ~path:"/snapshot" ~body
              ~query:(Jstr.append (v "?upto=") (Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| Jv.get t.local "seen" |]))) t "PUT" in
          if reply.status = 200 then set_state t reply.data else ignore (gone t reply);
          ok ()
    end
  end

let failure reply =
  let e = Jv.get reply.data "error" in
  Fut.return (Error (Jv.Error.v (
      if not (Jv.is_none e) then Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| e |])
      else if reply.status <> 0 then Jstr.append (v "HTTP ") (v (string_of_int reply.status)) else v "no network")))

(* The room, then the entries not read, then what it lacks from here *)
let refresh t =
  run t (fun () ->
      let* reply = find t in
      if reply.status = 200 then begin
        set_state t reply.data;
        let* _ = pull t in
        let* _ = if t.peers () = 0 then catch_up t else ok Jv.undefined in (* else they have it *)
        let* () = compact t in
        ok Jv.undefined
      end else begin
        if reply.status = 404 || reply.status = 403 then set_state t Jv.null;
        ok Jv.undefined
      end)

let keep t =
  run t (fun () ->
      (* Where it is, else in the first mailbox *)
      let* found = find t in
      if found.status <> 200 && found.status <> 404 then failure found
      else
        let* reply = request t "PUT" in
        if reply.status <> 200 && reply.status <> 201 then failure reply
        else begin
          if reply.status = 201 then forget t; (* a new room: it has nothing *)
          set_state t reply.data;
          let* _ = pull t in
          let* _ = catch_up t in
          ok Jv.undefined
        end)

let stop t =
  run t (fun () ->
      let* reply = request t "DELETE" in
      if reply.status <> 200 && reply.status <> 404 then failure reply
      else (set_state t Jv.null; ok Jv.undefined))

let listen target ev f = ignore (Jv.call target "addEventListener" [| Jv.of_string ev; f |])
let unlisten target ev f = ignore (Jv.call target "removeEventListener" [| Jv.of_string ev; f |])
let document () = Jv.get Jv.global "document"

let create urls share doc ~user ~author_of ~peers ~on_state ~on_away =
  let room = Jv.to_jstr (Jv.get share "room") in
  let urls = List.map (fun u -> Jstr.append u room) urls in
  let t = {
    urls; url = List.hd urls; storage_key = "texpresso.mailbox." ^ Jstr.to_string room; doc; user; author_of; peers;
    on_state; on_away; keys = guard (fun () -> room_keys (Jv.to_jstr (Jv.get share "key")));
    state = Jv.null; timer = None; ops = Fut.return (); destroyed = false; local = fresh_local (); changes = 0;
    origin = Jv.obj [||]; poll = 0; on_update = Jv.undefined; on_visible = Jv.undefined; on_online = Jv.undefined;
    on_hide = Jv.undefined } in
  (try
     let stored = Jv.call Dom.json "parse" [| Jv.call (Dom.storage ()) "getItem" [| Jv.of_string t.storage_key |] |] in
     ignore (Jv.call (Jv.get Jv.global "Object") "assign" [| t.local; if Jv.is_none stored then Jv.obj [||] else stored |])
   with Jv.Error _ -> ());
  t.on_update <- Jv.callback ~arity:2 (fun _ origin ->
      if not (Jv.strict_equal origin t.origin) then begin
        t.changes <- t.changes + 1;
        later t idle
      end;
      Jv.undefined);
  let refresh () = ignore (refresh t) in
  t.on_visible <- Jv.callback ~arity:1 (fun _ ->
      if Jv.strict_equal (Jv.get (document ()) "visibilityState") (Jv.of_string "hidden") then ignore (flush ~closing:true t)
      else refresh ();
      Jv.undefined);
  t.on_online <- Jv.callback ~arity:1 (fun _ -> refresh (); Jv.undefined);
  t.on_hide <- Jv.callback ~arity:1 (fun _ -> ignore (flush ~closing:true t); Jv.undefined);
  t

let start t =
  (* The project lacks some of what was read (the page closed before
     IndexedDB stored it): read it all again *)
  let mine = sv_of (Jv.call (y ()) "encodeStateVector" [| t.doc |]) in
  let lacking = List.exists (fun e ->
      let have = Jv.get' mine (Jv.to_jstr (Jv.Jarray.get e 0)) in
      (if Jv.is_none have then 0. else Jv.to_float have) < Jv.to_float (Jv.Jarray.get e 1))
      (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Object") "entries" [| Jv.get t.local "sv" |])) in
  if lacking then forget t;
  ignore (Jv.call t.doc "on" [| Jv.of_string "update"; t.on_update |]);
  listen (document ()) "visibilitychange" t.on_visible;
  listen Jv.global "online" t.on_online;
  listen Jv.global "pagehide" t.on_hide;
  t.poll <- Jv.to_int (Jv.call Jv.global "setInterval" [| Jv.callback ~arity:1 (fun _ -> ignore (refresh t); Jv.undefined);
                                                         Jv.of_int pull_ms |]);
  refresh t

let destroy t =
  t.destroyed <- true;
  Option.iter G.stop_timer t.timer;
  ignore (Jv.call Jv.global "clearInterval" [| Jv.of_int t.poll |]);
  ignore (Jv.call t.doc "off" [| Jv.of_string "update"; t.on_update |]);
  unlisten (document ()) "visibilitychange" t.on_visible;
  unlisten Jv.global "online" t.on_online;
  unlisten Jv.global "pagehide" t.on_hide

let exports =
  let promise f = Fut.to_promise ~ok:Fun.id (guard f) in
  Jv.obj [|
    "Mailbox", Jv.callback ~arity:4 (fun urls share doc o ->
        let urls = Jv.call (Jv.of_list Fun.id [ urls ]) "flat" [||] in
        let f k = Jv.get o k in
        let call k default args = let g = f k in if Jv.is_undefined g then default () else Jv.apply g args in
        let t = create (Jv.to_list Jv.to_jstr urls) share doc
            ~user:(fun () -> Jv.apply (f "user") [||])
            ~author_of:(fun client -> call "authorOf" (fun () -> Jv.null) [| client |])
            ~peers:(fun () -> Jv.to_int (call "peers" (fun () -> Jv.of_int 0) [||]))
            ~on_state:(fun s -> ignore (call "onState" (fun () -> Jv.undefined) [| s |]))
            ~on_away:(fun users authors -> ignore (call "onAway" (fun () -> Jv.undefined) [| Jv.of_list Fun.id users; authors |])) in
        let o = Jv.obj [|
            "_ml", Jv.repr t;
            "start", Jv.callback ~arity:1 (fun _ -> promise (fun () -> start t));
            "destroy", Jv.callback ~arity:1 (fun _ -> destroy t; Jv.undefined);
            "alone", Jv.callback ~arity:1 (fun _ -> alone t; Jv.undefined);
            "refresh", Jv.callback ~arity:1 (fun _ -> promise (fun () -> refresh t));
            "keep", Jv.callback ~arity:1 (fun _ -> promise (fun () -> keep t));
            "stop", Jv.callback ~arity:1 (fun _ -> promise (fun () -> stop t));
            "forget", Jv.callback ~arity:1 (fun _ -> forget t; Jv.undefined);
            "flush", Jv.callback ~arity:1 (fun o ->
                let opt k = Js.truthy (if Jv.is_none o then Jv.undefined else Jv.get o k) in
                promise (fun () -> flush ~alone:(opt "alone") ~closing:(opt "closing") t));
          |] in
        t.origin <- o;
        Js.getter o "state" (fun () -> t.state);
        Js.getter o "url" (fun () -> Jv.of_jstr t.url);
        Js.getter o "local" (fun () -> t.local);
        o);
  |]
