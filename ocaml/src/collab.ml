(*   let share = new_share ()                   { room, key }
     let shared = create project share ~is_open ...
     start shared ~seed
     connect shared / destroy shared

   A peer is known to Yjs (the origin of its updates) by an origin of its
   own.

   (A port of ui/collab.js.) *)

open Brr
open Collab_protocol

let v = Jstr.v
let guard = Sync.guard
let ( let* ) = Sync.( let* )
let ok = Sync.ok

let ping_interval = 30000
let connect_timeout = 20000 (* a peer that does not connect by then is dropped *)
let chunk_size = 16 * 1024 (* bytes per data channel message *)
let high_water = 1 lsl 20 (* pause sending above this buffered amount *)
let msg_sync = 0 and msg_awareness = 1
let nobody = 0. (* the Yjs client of the files as they were when shared *)

let warn l = Console.warn l
let set_timeout ms f = G.set_timeout ~ms f
let clear_timeout id = G.stop_timer id

(* [a < b] of JavaScript, for strings *)
let less a b =
  let la = Js.Str.length a and lb = Js.Str.length b in
  let rec from i =
    if i >= la || i >= lb then la < lb
    else
      let ca = Js.Str.code_at a i and cb = Js.Str.code_at b i in
      if ca <> cb then ca < cb else from (i + 1) in
  from 0

(* -----------------------------------------------------------
   Links
   ----------------------------------------------------------- *)
let base64url = Dropbox.base64url
let unbase64url = Mailbox.unbase64url
let random n = Dropbox.random_bytes n

let new_share () : Share.t =
  let room = base64url (random 16) in
  { room; key = base64url (random 16) }

(* The page with #join=room.key: the key stays in the browser (the
   fragment is not sent to the server) *)
let share_link (share : Share.t) =
  let fragment = Jstr.concat [ v "join="; share.room; v "."; share.key ] in
  Uri.to_jstr (Result.get_ok (Uri.with_uri ~fragment (Window.location G.window)))

(* Forget the document of a share kept in this browser *)
let forget_share (share : Share.t) : unit Fut.t =
  Yjs.Persistence.delete_database (Jstr.append (v "texpresso-share-") share.room)

let join_re = lazy (Js.re {|^([A-Za-z0-9_-]{8,64})\.([A-Za-z0-9_-]{22})$|})
let parse_join value : Share.t option =
  match Js.exec (Lazy.force join_re) value with
  | Some m -> Some { room = Option.get (Js.group m 1); key = Option.get (Js.group m 2) }
  | None -> None

(* -----------------------------------------------------------
   The user, as other peers see them (name and cursor color)
   ----------------------------------------------------------- *)
let user_key = "texpresso.user"
let colors = [| "#30bced"; "#6eeb83"; "#ffbc42"; "#ee6352"; "#9ac2c9"; "#8acb88"; "#1be7ff"; "#d17ee8"; "#f7a072" |]

let set_user user = User.save user_key user

let get_user () =
  match User.load user_key with
  | Some user -> user
  | None ->
    let name = Printf.sprintf "Guest %d" (int_of_float (Float.floor (math_random () *. 900.)) + 100) in
    let color = colors.(int_of_float (Float.floor (math_random () *. float (Array.length colors)))) in
    let user = User.v ~name:(v name) ~color:(v color) in
    set_user user;
    user

(* The id of this browser in a shared project, its own (random, kept here
   per room): the others tell its messages in the chat by it (app_chat.ml),
   across renames; nothing links it to the other projects, nor to the id of
   feedback and crash reports. (Storage blocked: one each time.) *)
let member_id (share : Share.t) =
  let key = "texpresso.chat.id." ^ Jstr.to_string share.room in
  match Local_storage.get_item key with
  | Some id when not (Jstr.is_empty id) -> id
  | _ -> let id = random_uuid () in Local_storage.set_item key id; id

let user_state share user = User.state user ~uid:(member_id share)

(* -----------------------------------------------------------
   Signalling: a WebSocket per room, messages encrypted with AES-GCM
   ----------------------------------------------------------- *)
type signaling = {
  url : Jstr.t;
  key : Brr_webcrypto.Crypto_key.t Fut.or_error;
  on_message : Signal.t -> unit;
  on_open : unit -> unit;
  mutable ws : Web_socket.t option;
  mutable closed : bool;
  mutable delay : int;
}

let subtle () = Brr_webcrypto.Crypto.subtle Brr_webcrypto.Crypto.crypto
let buffer_bytes b = Tarray.of_buffer Tarray.Uint8 b

let rec connect_signaling s =
  if not s.closed then begin
    let ws = Web_socket.create s.url in
    s.ws <- Some ws;
    let ping = ref 0 in
    Web_socket.on_open ws (fun () ->
        s.delay <- 1000;
        ping := G.set_interval ~ms:ping_interval (fun () -> Web_socket.send_text ws (v "ping"));
        s.on_open ());
    Web_socket.on_message ws (function
        | `Text _ -> () (* pong *)
        | `Binary data ->
          let received = guard (fun () ->
              let* key = s.key in
              let* plain = Brr_webcrypto.Subtle_crypto.decrypt (subtle ()) (aes_gcm ~iv:(Tarray.sub ~stop:12 data)) key
                  (Tarray.sub ~start:12 data) in
              s.on_message (Signal.decode (buffer_bytes plain));
              ok ()) in
          Fut.await received (function
              | Ok () -> ()
              | Error err -> warn [ v "collab: dropped a signalling message:"; err ]));
    Web_socket.on_close ws (fun () ->
        G.stop_timer !ping;
        if (match s.ws with Some w -> w == ws | None -> false) && not s.closed then begin
          (* Again later, waiting longer each time *)
          ignore (set_timeout s.delay (fun () -> connect_signaling s));
          s.delay <- Int.min (s.delay * 2) 30000
        end)
  end

let signaling url key on_message on_open =
  let key =
    Brr_webcrypto.Subtle_crypto.import_key (subtle ()) Brr_webcrypto.Crypto_key.Format.raw
      (`Buffer (Tarray.buffer (Tarray.slice (unbase64url key)))) (Brr_webcrypto.Crypto_algo.v (v "AES-GCM"))
      ~extractable:false ~usages:Brr_webcrypto.Crypto_key.Usage.[ encrypt; decrypt ] in
  let s = { url; key; on_message; on_open; ws = None; closed = false; delay = 1000 } in
  connect_signaling s;
  s

let signaling_open s =
  match s.ws with Some ws -> Web_socket.is_open ws | None -> false

let send_signal s (message : Signal.t) : unit Fut.or_error =
  guard (fun () ->
      let iv = random 12 in
      let* key = s.key in
      let plain = Signal.encode message in
      let* cipher = Brr_webcrypto.Subtle_crypto.encrypt (subtle ()) (aes_gcm ~iv) key plain in
      let cipher = buffer_bytes cipher in
      let data = Tarray.create Tarray.Uint8 (12 + Tarray.length cipher) in
      Tarray.set_tarray data ~dst:0 iv;
      Tarray.set_tarray data ~dst:12 cipher;
      (match s.ws with Some ws when signaling_open s -> Web_socket.send_bytes ws data | _ -> ());
      ok ())

let close_signaling s =
  s.closed <- true;
  Option.iter Web_socket.close s.ws

(* -----------------------------------------------------------
   A connection to another peer: a data channel carrying Yjs messages,
   split in chunks. The first byte of a chunk is 1 for the last chunk of a
   message, else 0 (the channel is ordered, chunks of a message are sent
   together).

   The mesh of peers of a room. Each peer announces itself (hello); of two
   peers, the one with the smaller id makes the offer.
   ----------------------------------------------------------- *)
type peer = {
  provider : provider;
  id : Jstr.t;
  mutable channel : Webrtc.Data_channel.t option;
  queue : Tarray.uint8 Queue.t;
  mutable received : Tarray.uint8 list; (* reversed *)
  mutable clients : Yjs.client list; (* awareness client ids of this peer, in order *)
  mutable closed : bool;
  mutable ops : unit Fut.t; (* signalling messages, handled in order *)
  pc : Webrtc.Peer_connection.t;
  mutable timeout : G.timer_id;
  origin : Yjs.origin; (* the peer for Yjs *)
}

and provider = {
  doc : Yjs.doc;
  awareness : Yjs.Awareness.t;
  ice_servers : Webrtc.Ice_servers.t;
  on_peers : int -> unit;
  pid : Jstr.t;
  mutable peers : (Jstr.t * peer) list; (* id → peer, in the order of a Map *)
  mutable retry : G.timer_id;
  mutable signaling : signaling option;
  mutable on_update : Yjs.listener option;
  mutable on_awareness : Yjs.listener option;
  mutable on_unload : (unit -> unit);
  mutable unload_listener : Ev.listener option;
  mutable destroyed : bool;
}

(* (the origins of the peers: Yjs gives them back with their updates) *)
let peer_mark = "__texpresso_collab_peer"
let is_peer origin = Yjs.Origin.has_tag origin peer_mark

let sig_of p = Option.get p.signaling

let channel_open (p : peer) = match p.channel with Some c -> Webrtc.Data_channel.is_open c | None -> false

let count t = List.length (List.filter (fun (_, p) -> channel_open p) t.peers)

let concat chunks =
  match chunks with
  | [ c ] -> c
  | _ ->
    let n = List.fold_left (fun n c -> n + Tarray.length c) 0 chunks in
    let result = Tarray.create Tarray.Uint8 n in
    ignore (List.fold_left (fun at c -> Tarray.set_tarray result ~dst:at c; at + Tarray.length c) 0 chunks);
    result

let awareness_message t clients =
  let enc = Yjs.Encoder.create () in
  Yjs.Encoder.write_var_uint enc msg_awareness;
  Yjs.Encoder.write_var_uint8_array enc (Yjs.Awareness_protocol.encode_update t.awareness clients);
  Yjs.Encoder.to_uint8 enc

let rec pump (p : peer) =
  match p.channel with
  | Some channel when channel_open p ->
    let rec loop () =
      if not (Queue.is_empty p.queue) && Webrtc.Data_channel.buffered_amount channel < float high_water then
        match Webrtc.Data_channel.send channel (Queue.pop p.queue) with
        | Ok () -> loop ()
        | Error err ->
          warn [ Jstr.concat [ v "collab: cannot send to "; p.id; v ":" ]; err ];
          close_peer p in
    loop ()
  | _ -> ()

and close_peer (p : peer) =
  if not p.closed then begin
    p.closed <- true;
    clear_timeout p.timeout;
    Option.iter Webrtc.Data_channel.close p.channel;
    Webrtc.Peer_connection.close p.pc;
    on_peer_close p.provider p
  end

and on_peer_close t (p : peer) =
  (match List.find_map (fun (k, q) -> if Js.Str.equal k p.id then Some q else None) t.peers with
   | Some q when q == p -> t.peers <- List.filter (fun (_, q) -> q != p) t.peers
   | _ -> ());
  let own = Yjs.Doc.client_id t.doc in
  let gone = List.filter (fun c -> not (Float.equal c own)) p.clients in
  if not (List.is_empty gone) then Yjs.Awareness_protocol.remove_states t.awareness gone p.origin;
  t.on_peers (count t);
  (* The connection failed, or the peer left: tell the others we are here,
     in case it is still there (a hello would close their connections) *)
  if not t.destroyed then begin
    clear_timeout t.retry;
    t.retry <- set_timeout 3000 (fun () ->
        ignore (send_signal (sig_of t) { kind = Here; from = Some t.pid; to_ = None }))
  end

let send_peer (p : peer) message =
  if not p.closed then begin
    let len = Tarray.length message in
    let at = ref 0 in
    while !at < len || !at = 0 do
      let end_ = Int.min (!at + chunk_size) len in
      let chunk = Tarray.create Tarray.Uint8 (1 + end_ - !at) in
      Tarray.fill ~start:0 ~stop:1 (if end_ = len then 1 else 0) chunk;
      Tarray.set_tarray chunk ~dst:1 (Tarray.sub ~start:!at ~stop:end_ message);
      Queue.push chunk p.queue;
      at := !at + chunk_size
    done;
    pump p
  end

let run (p : peer) op =
  p.ops <- Fut.bind p.ops (fun () ->
      Fut.map (function
          | Ok () -> ()
          | Error err ->
            warn [ Jstr.concat [ v "collab: connection to "; p.id; v ":" ]; err ];
            close_peer p)
        (guard op))

let signal t to_ ?sdp ?candidate () =
  ignore (send_signal (sig_of t) { kind = Signal { sdp; candidate }; from = Some t.pid; to_ = Some to_ })

let hello t = ignore (send_signal (sig_of t) { kind = Hello; from = Some t.pid; to_ = None })

let on_peer_open t p =
  let enc = Yjs.Encoder.create () in
  Yjs.Encoder.write_var_uint enc msg_sync;
  Yjs.Sync_protocol.write_sync_step1 enc t.doc;
  send_peer p (Yjs.Encoder.to_uint8 enc);
  send_peer p (awareness_message t (Yjs.Awareness.clients t.awareness));
  t.on_peers (count t)

let on_peer_message t (p : peer) message =
  let dec = Yjs.Decoder.create message in
  let kind = Yjs.Decoder.read_var_uint dec in
  if Float.equal kind (float msg_sync) then begin
    let enc = Yjs.Encoder.create () in
    Yjs.Encoder.write_var_uint enc msg_sync;
    Yjs.Sync_protocol.read_sync_message dec enc t.doc p.origin;
    if Yjs.Encoder.length enc > 1 then send_peer p (Yjs.Encoder.to_uint8 enc)
  end else if Float.equal kind (float msg_awareness) then begin
    let update = Yjs.Decoder.read_var_uint8_array dec in
    (* The clients of this peer, to remove when it leaves *)
    let dd = Yjs.Decoder.create update in
    let n = ref (Yjs.Decoder.read_var_uint dd) in
    while !n > 0. do
      let client = Yjs.Decoder.read_var_uint dd in
      if not (List.exists (Float.equal client) p.clients) then p.clients <- p.clients @ [ client ];
      ignore (Yjs.Decoder.read_var_uint dd);
      ignore (Yjs.Decoder.read_var_string dd);
      n := !n -. 1.
    done;
    Yjs.Awareness_protocol.apply_update t.awareness update p.origin
  end

let set_channel t (p : peer) channel =
  p.channel <- Some channel;
  Webrtc.Data_channel.setup channel ~low_threshold:(high_water / 2)
    ~on_open:(fun () -> on_peer_open t p)
    ~on_close:(fun () -> close_peer p)
    ~on_low:(fun () -> pump p)
    ~on_message:(fun chunk ->
        p.received <- Tarray.sub ~start:1 chunk :: p.received;
        if Js.byte chunk 0 = 1 then begin
          let message = concat (List.rev p.received) in
          p.received <- [];
          on_peer_message t p message
        end)

let new_peer t id initiator =
  let pc = Webrtc.Peer_connection.create ~ice_servers:t.ice_servers in
  let origin = Yjs.Origin.make ~tag:peer_mark ~id in
  let p = { provider = t; id; channel = None; queue = Queue.create (); received = []; clients = []; closed = false;
            ops = Fut.return (); pc; timeout = 0; origin } in
  p.timeout <- set_timeout connect_timeout (fun () -> if not (channel_open p) then close_peer p);
  Webrtc.Peer_connection.on_ice_candidate pc (fun candidate ->
      signal t id ~candidate ());
  Webrtc.Peer_connection.on_connection_state_change pc (fun s ->
      if Js.Str.equal s (v "failed") || Js.Str.equal s (v "closed") then close_peer p);
  if initiator then begin
    set_channel t p (Webrtc.Peer_connection.create_data_channel pc (v "yjs") ~ordered:true);
    run p (fun () ->
        let* offer = Webrtc.Peer_connection.create_offer pc in
        let* () = Webrtc.Peer_connection.set_local_description pc offer in
        signal t id ~sdp:(Webrtc.Peer_connection.local_description pc) ();
        ok ())
  end else
    Webrtc.Peer_connection.on_data_channel pc (fun channel -> set_channel t p channel);
  p

let on_peer_signal (p : peer) sdp candidate =
  let pc = p.pc in
  run p (fun () ->
      match sdp, candidate with
      | Some sdp, _ ->
        let* () = Webrtc.Peer_connection.set_remote_description pc sdp in
        if Webrtc.Description.is_offer sdp then begin
          let* answer = Webrtc.Peer_connection.create_answer pc in
          let* () = Webrtc.Peer_connection.set_local_description pc answer in
          signal p.provider p.id ~sdp:(Webrtc.Peer_connection.local_description pc) ();
          ok ()
        end else ok ()
      | None, Some candidate -> Webrtc.Peer_connection.add_ice_candidate pc candidate
      | None, None -> ok ())

let connect_to t id initiator =
  let p = new_peer t id initiator in
  (* (Map.set: in place when there) *)
  if List.exists (fun (k, _) -> Js.Str.equal k id) t.peers then
    t.peers <- List.map (fun (k, q) -> if Js.Str.equal k id then k, p else k, q) t.peers
  else t.peers <- t.peers @ [ id, p ];
  p

let find_peer t id = List.find_map (fun (k, p) -> if Js.Str.equal k id then Some p else None) t.peers

let on_signal t (m : Signal.t) =
  match m.from with
  | Some from when not (Js.Str.equal from t.pid) && (match m.to_ with Some to_ -> Js.Str.equal to_ t.pid | None -> true) ->
    let peer = find_peer t from in
    (match m.kind with
     | Hello | Here ->
       let go = match peer with
         | Some p when not p.closed ->
           (* It started again: forget the former connection *)
           (match m.kind with Hello -> close_peer p; true | _ -> false)
         | _ -> true in
       if go then
         if less t.pid from then ignore (connect_to t from true)
         else ignore (send_signal (sig_of t) { kind = Here; from = Some t.pid; to_ = Some from })
     | Signal { sdp; candidate } ->
       let peer = match peer, sdp with
         | None, Some sdp when Webrtc.Description.is_offer sdp -> Some (connect_to t from false)
         | p, _ -> p in
       Option.iter (fun p -> on_peer_signal p sdp candidate) peer
     | Bye -> Option.iter close_peer peer
     | Other -> ())
  | _ -> ()

let pagehide = Ev.Type.void (v "pagehide")

let create_provider doc awareness ~(share : Share.t) ~signaling:url ~ice_servers ~on_peers =
  let t = { doc; awareness; ice_servers; on_peers; pid = base64url (random 9); peers = [];
            retry = 0; signaling = None; on_update = None; on_awareness = None;
            on_unload = (fun () -> ()); unload_listener = None; destroyed = false } in
  t.signaling <- Some (signaling (Jstr.append url share.room) share.key (fun m -> on_signal t m) (fun () -> hello t));
  let broadcast message = List.iter (fun (_, p) -> if channel_open p then send_peer p message) t.peers in
  t.on_update <- Some (Yjs.Doc.on_update doc (fun update origin ->
      if not (is_peer origin) then begin (* from a peer: it has it *)
        let enc = Yjs.Encoder.create () in
        Yjs.Encoder.write_var_uint enc msg_sync;
        Yjs.Sync_protocol.write_update enc update;
        broadcast (Yjs.Encoder.to_uint8 enc)
      end));
  t.on_awareness <- Some (Yjs.Awareness.on_update awareness (fun clients origin ->
      if not (is_peer origin) then broadcast (awareness_message t clients)));
  t.on_unload <- (fun () ->
      Yjs.Awareness_protocol.remove_states awareness [ Yjs.Doc.client_id doc ] (Yjs.Origin.of_string "unload"));
  t.unload_listener <- Some (Ev.listen pagehide (fun _ -> t.on_unload ()) (Window.as_target G.window));
  t

let destroy_provider t : unit Fut.or_error =
  t.destroyed <- true;
  clear_timeout t.retry;
  t.on_unload (); (* the others remove our cursor *)
  Option.iter (Yjs.Doc.off_update t.doc) t.on_update;
  Option.iter (Yjs.Awareness.off_update t.awareness) t.on_awareness;
  Option.iter Ev.unlisten t.unload_listener;
  Fut.bind (send_signal (sig_of t) { kind = Bye; from = Some t.pid; to_ = None }) (fun _ ->
      guard (fun () ->
          close_signaling (sig_of t);
          List.iter (fun (_, p) -> close_peer p) t.peers;
          ok ()))

(* -----------------------------------------------------------
   A shared project: the project and its Yjs document, kept the same
   ----------------------------------------------------------- *)
let same_bytes (a : Tarray.uint8) (b : Tarray.uint8) =
  let n = Tarray.length a in
  n = Tarray.length b
  && (let rec from i = i >= n || (Js.byte a i = Js.byte b i && from (i + 1)) in from 0)

(* Change a Y.Text into a text, by replacing only what differs *)
let set_text ytext text =
  let old = Yjs.Text.to_jstr ytext in
  if not (Js.Str.equal old text) then begin
    let lo = Jstr.length old and lt = Jstr.length text in
    let code s i = Js.Str.code_at s i in
    let start = ref 0 in
    while !start < lo && !start < lt && code old !start = code text !start do incr start done;
    let start = !start in
    let end_ = ref 0 in
    while !end_ < lo - start && !end_ < lt - start && code old (lo - 1 - !end_) = code text (lt - 1 - !end_) do incr end_ done;
    let end_ = !end_ in
    Yjs.Doc.transact (Yjs.Text.doc ytext) (fun () ->
        Yjs.Text.delete ytext start (lo - start - end_);
        Yjs.Text.insert ytext start (Jstr.slice ~start ~stop:(lt - end_) text))
  end

type shared = {
  project : Project.t;
  share : Share.t;
  is_open : Jstr.t -> bool;
  signaling_url : Jstr.t;
  ice_servers : Webrtc.Ice_servers.t;
  shared_on_peers : int -> unit;
  on_name : Jstr.t -> unit;
  on_bundle : Jstr.t -> unit;
  on_engine : Jstr.t -> unit;
  sdoc : Yjs.doc;
  files : Yjs.map;
  meta : Yjs.map;
  sawareness : Yjs.Awareness.t;
  undo_managers : Yjs.Undo_manager.t Js.Tbl.t; (* path → Y.UndoManager *)
  (* The users of the clients seen since the page was opened, kept when
     they leave: client → { name, color } (see authors.ml), a Map *)
  authors : Client_users.t;
  mutable provider : provider option;
  mutable applying : bool; (* changes from the document are put in the project *)
  persistence : Yjs.Persistence.t;
  mutable mailbox : Mailbox.t option;
  mutable sdestroyed : bool;
}

let transact t f = Yjs.Doc.transact t.sdoc f
let meta_set t k x = Yjs.Map.set_string t.meta k x

(* The modules not typed yet (Mailbox, Project), as JavaScript *)
let kept_of_mailbox state = Room.of_jv state
let mailbox_result fut = Fut.map (Result.map ignore) fut
let meta_jv : Yjs.Map.string_value -> Jv.t = function
  | Undefined -> Jv.undefined | Null -> Jv.null | String s -> Jv.of_jstr s

let can_keep t = Option.is_some t.mailbox
let kept t = match t.mailbox with Some m -> kept_of_mailbox (Mailbox.state m) | None -> None
let keep t = match t.mailbox with Some m -> mailbox_result (Mailbox.keep m) | None -> Room.missing "keep"
let stop_keeping t = match t.mailbox with Some m -> mailbox_result (Mailbox.stop m) | None -> Room.missing "stop"
let peers t = match t.provider with Some p -> count p | None -> 0

(* A file of the project into the document *)
let put_file t path =
  match Project.file t.project path with
  | None -> Yjs.Map.delete t.files path
  | Some bytes ->
    let value = Yjs.Map.file t.files path in
    if Project.is_text path (Some bytes) then begin
      let text = Project.decode_text bytes in
      match value with
      | Text ytext -> set_text ytext text
      | _ -> Yjs.Map.set_text t.files path (Yjs.Text.create text)
    end else
      match value with
      | Bytes b when same_bytes b bytes -> ()
      | _ -> Yjs.Map.set_bytes t.files path bytes

let on_local t (change : Project.change) =
  transact t (fun () ->
      List.iter (fun path -> Yjs.Map.delete t.files path) change.remove;
      List.iter (put_file t) change.put;
      if change.main_changed then meta_set t "main" (Project.main t.project))

let set_name t name = meta_set t "name" (Some name)
let set_bundle t bundle = meta_set t "bundle" (Some bundle)
let set_engine t engine = meta_set t "engine" (Some engine)

let on_remote_meta t =
  t.applying <- true;
  Fun.protect ~finally:(fun () -> t.applying <- false) (fun () ->
      let project = t.project in
      (match Yjs.Map.string t.meta "main" with
       | Undefined -> ()
       | m ->
         let main = match m with String s -> Some s | _ -> None in
         if not (Option.equal Js.Str.equal main (Project.main project))
            && (match main with None -> true | Some m -> Project.has project m) then
           Project.set_main project main);
      let name = match Yjs.Map.string t.meta "name" with String s when not (Jstr.is_empty s) -> Some s | _ -> None in
      let named = Option.is_some name in
      (match name with Some name when not (Js.Str.equal name project.name) -> t.on_name name | _ -> ());
      (* Once the document has come (with a name): shared before bundles
         had names, it has none *)
      let bundle = Project.bundle_name (meta_jv (Yjs.Map.string t.meta "bundle")) in
      let same_bundle = Js.Str.equal bundle project.bundle in
      if named && not same_bundle then t.on_bundle bundle;
      (* (none: shared before there was a choice, XeLaTeX) *)
      let engine = Project.engine_name (meta_jv (Yjs.Map.string t.meta "engine")) in
      if named && same_bundle && not (Js.Str.equal engine project.engine) then t.on_engine engine)

let apply t paths =
  if not (List.is_empty paths) then begin
    let put = ref [] in
    t.applying <- true;
    Fun.protect ~finally:(fun () -> t.applying <- false) (fun () ->
        List.iter (fun path ->
            match Yjs.Map.file t.files path with
            | Absent -> if Project.has t.project path then Project.remove t.project path
            | value ->
              let data = match value with
                | Text ytext -> Js.encode (Yjs.Text.to_jstr ytext)
                | Bytes b | Other b -> b
                | Absent -> assert false in
              Project.put_file ~silent:true t.project path data;
              put := path :: !put) paths;
        if not (List.is_empty !put) then Project.notify t.project (Project.change ~put:(List.rev !put) ()));
    (* The main file may have come before its file *)
    on_remote_meta t
  end

let same t path (value : Yjs.Map.file) =
  match Project.file t.project path with
  | None -> false
  | Some data ->
    match value with
    | Text ytext -> same_bytes (Js.encode (Yjs.Text.to_jstr ytext)) data
    | Bytes b | Other b -> same_bytes b data
    | Absent -> false

(* The project like the document. Files only in the project (added while
   the document could not be saved) go in the document. *)
let pull t =
  let changed = List.filter_map (fun (path, value) -> if same t path value then None else Some path)
      (Yjs.Map.files t.files) in
  apply t changed;
  let extra = List.filter (fun p -> not (Yjs.Map.has t.files p)) (Project.keys t.project) in
  if not (List.is_empty extra) then transact t (fun () -> List.iter (put_file t) extra);
  on_remote_meta t

let on_remote t events =
  let paths = ref [] and replaced = ref [] in
  let add l x = if not (List.exists (Js.Str.equal x) !l) then l := x :: !l in
  List.iter (fun event ->
      if Yjs.Map.Event.target_is event t.files then
        List.iter (fun key -> add paths key; add replaced key) (Yjs.Map.Event.keys event)
      else Option.iter (add paths) (Yjs.Map.Event.path_key event)) events;
  (* The open file gets the edits of its text in the editor *)
  apply t (List.filter (fun p -> List.exists (Js.Str.equal p) !replaced || not (t.is_open p)) (List.rev !paths))

(* Load the document, then put in it the project's files if seed (the
   first time it is shared), else make the project like it *)
let start t ~seed : unit Fut.or_error =
  let* () = Yjs.Persistence.when_synced t.persistence in
  if seed then
    (* The files as they are when shared were written by nobody: their
       text is not marked as the sharer's (see authors.ml) *)
    Yjs.Doc.as_client t.sdoc nobody (fun () ->
        transact t (fun () ->
            List.iter (put_file t) (Project.keys t.project);
            let p = t.project in
            meta_set t "main" (Project.main p);
            List.iter (fun (k, x) -> meta_set t k (Some x)) [ "name", p.name; "bundle", p.bundle; "engine", p.engine ]))
  else pull t;
  Yjs.Map.observe_deep t.files (fun events ~local -> if not local then on_remote t events);
  Yjs.Map.observe t.meta (fun ~local -> if not local then on_remote_meta t);
  Project.on_change t.project (fun change -> if not (t.applying || t.sdestroyed) then on_local t change);
  ok ()

let connect t =
  if Option.is_none t.provider then begin
    Option.iter (fun m -> ignore (Mailbox.start m)) t.mailbox;
    t.provider <- Some (create_provider t.sdoc t.sawareness ~share:t.share
                          ~signaling:t.signaling_url ~ice_servers:t.ice_servers
                          ~on_peers:(fun count ->
                              (* The others left: the mailbox stores after a pause *)
                              if count = 0 then Option.iter Mailbox.alone t.mailbox;
                              t.shared_on_peers count))
  end

(* The users here, this one first: [{ name, color, self }] *)
let users t =
  let own = Yjs.Doc.client_id t.sdoc in
  let users = List.filter_map (fun (client, state) ->
      match User.of_state state with
      | Some user ->
        let self = Float.equal client own in
        Some (self, User.with_self user self)
      | None -> None) (Yjs.Awareness.states t.sawareness) in
  List.map snd (List.stable_sort (fun (a, _) (b, _) -> Bool.compare b a) users)

let set_user_name t name =
  let user = User.with_name (get_user ()) name in
  set_user user;
  User.local t.sawareness (user_state t.share user)

let text t path =
  match Yjs.Map.file t.files path with Text ytext -> Some ytext | _ -> None

let undo_manager t path =
  let ytext = Option.get (text t path) in
  let manager = Js.Tbl.find_opt t.undo_managers path in
  match manager with
  | Some m when Yjs.Undo_manager.is_of m ytext -> m
  | _ ->
    Option.iter Yjs.Undo_manager.destroy manager;
    let m = Yjs.Undo_manager.create ytext in
    Js.Tbl.replace t.undo_managers path m;
    m

let flush_mailbox t = match t.mailbox with Some m -> mailbox_result (Mailbox.flush m) | None -> ok ()

let destroy t : unit Fut.or_error =
  t.sdestroyed <- true;
  let* () = flush_mailbox t in
  Option.iter Mailbox.destroy t.mailbox;
  let* () = match t.provider with Some p -> destroy_provider p | None -> ok () in
  t.provider <- None;
  Js.Tbl.iter (fun _ m -> Yjs.Undo_manager.destroy m) t.undo_managers;
  let* () = Yjs.Persistence.destroy t.persistence in
  Yjs.Doc.destroy t.sdoc;
  ok ()

(* Stop sharing: forget the document (the project keeps its files) *)
let clear t : unit Fut.or_error =
  t.sdestroyed <- true;
  let* () = flush_mailbox t in
  Option.iter (fun m -> Mailbox.destroy m; Mailbox.forget m) t.mailbox;
  let* () = match t.provider with Some p -> destroy_provider p | None -> ok () in
  t.provider <- None;
  let* () = Yjs.Persistence.clear_data t.persistence in
  Yjs.Doc.destroy t.sdoc;
  ok ()

let create project (share : Share.t) ~is_open ~signaling ~ice_servers ~on_peers ~on_name ~on_bundle ~on_engine
    ~mailbox ~on_kept ~on_away =
  let doc = Yjs.Doc.create () in
  let awareness = Yjs.Awareness.create doc in
  let authors = Client_users.create () in
  let persistence = Yjs.Persistence.create (Jstr.append (v "texpresso-share-") share.room) doc in
  let t = {
    project; share; is_open; signaling_url = signaling; ice_servers; shared_on_peers = on_peers; on_name; on_bundle;
    on_engine; sdoc = doc; files = Yjs.Doc.get_map doc "files"; meta = Yjs.Doc.get_map doc "meta";
    sawareness = awareness; undo_managers = Js.Tbl.create 4; authors; provider = None; applying = false; persistence;
    mailbox = None; sdestroyed = false } in
  ignore (Yjs.Awareness.on_change awareness (fun () ->
      List.iter (fun (client, state) ->
          Option.iter (Client_users.replace authors client) (User.of_state state)) (Yjs.Awareness.states awareness)));
  User.local awareness (user_state share (get_user ()));
  if not (List.is_empty mailbox) then
    t.mailbox <- Some (Mailbox.create mailbox (Share.to_jv share) (Yjs.Doc.to_jv doc)
                         ~user:(fun () -> User.to_jv (User.basic (get_user ())))
                         ~author_of:(fun client ->
                             match Client_users.find authors (Jv.to_float client) with
                             | Some u -> User.to_jv u
                             | None -> Jv.undefined)
                         ~peers:(fun () -> peers t)
                         ~on_state:(fun state ->
                             let state = kept_of_mailbox state in
                             Kept.local awareness (Option.is_some state);
                             on_kept state)
                         ~on_away:(fun users away ->
                             Client_users.add_all authors (Client_users.of_jv away);
                             on_away (List.map User.of_jv users)));
  (* Another peer keeps the room, or stopped: read it *)
  let others_kept = ref false in
  ignore (Yjs.Awareness.on_change awareness (fun () ->
      let own = Yjs.Doc.client_id doc in
      let kept = List.exists (fun (client, state) -> Kept.of_state state && not (Float.equal client own))
          (Yjs.Awareness.states awareness) in
      (match t.mailbox with
       | Some m when not (Bool.equal kept !others_kept)
                     && not (Bool.equal kept (Option.is_some (kept_of_mailbox (Mailbox.state m)))) ->
         ignore (Mailbox.refresh m)
       | _ -> ());
      others_kept := kept));
  t
