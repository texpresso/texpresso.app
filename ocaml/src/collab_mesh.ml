(* The connections of a shared project to its peers: a WebRTC data channel
   to each, carrying Yjs messages (sync and awareness), found through a
   signalling WebSocket per room whose messages are encrypted with the key
   of the share (see collab.ml) *)

open Brr
open Collab_protocol

let v = Jstr.v
let guard = Fut_result.guard
let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok

let ping_interval = 30000
let connect_timeout = 20000 (* a peer that does not connect by then is dropped *)
let chunk_size = 16 * 1024 (* bytes per data channel message *)
let high_water = 1 lsl 20 (* pause sending above this buffered amount *)
let msg_sync = 0 and msg_awareness = 1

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

let base64url = Base64url.encode
let unbase64url = Base64url.decode
let random n = Js_crypto.random_bytes n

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
              let* plain = Brr_webcrypto.Subtle_crypto.decrypt (subtle ()) (Aes_gcm.params ~iv:(Tarray.sub ~stop:12 data)) key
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
      let* cipher = Brr_webcrypto.Subtle_crypto.encrypt (subtle ()) (Aes_gcm.params ~iv) key plain in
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
  provider : t;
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

and t = {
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

let concat = Uint8.concat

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

let create doc awareness ~(share : Share.t) ~signaling:url ~ice_servers ~on_peers =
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

let destroy t : unit Fut.or_error =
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
