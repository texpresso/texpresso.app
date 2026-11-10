(* Shared projects: the files of a project, edited by several browsers at
   once. Peers connect directly to each other (WebRTC); the signalling
   server (cloudflare/worker.js) only relays the messages that set up these
   connections, encrypted with a key that only the peers have.

     let share = new_share ()                   { room, key }
     share_link share                           the address that joins it
     let shared = Shared.create project share ~is_open ...
     start shared ~seed                         seed: put the project's files in
     text shared path                           Y.Text of a text file, or null
     connect shared / destroy shared
     kept shared, keep shared, stop_keeping shared   the mailbox (below)

   The files are a Yjs document: files (path → Y.Text for text, Uint8Array
   otherwise) and meta (main, name, bundle). It is kept in IndexedDB, next
   to the project, which mirrors it: changes from other peers are put in
   the project, and changes of the project made outside of the editor are
   put in the document. The editor edits the Y.Text of the open file
   directly (see yCollab in index.html).

   With a mailbox (mailbox.ml), the changes can be kept on a server,
   encrypted, for those who come back after the others have left: kept is
   the state of the room there, or null. Peers tell the others when their
   room is kept (awareness: kept), who then read it.

   Yjs, its protocols, WebRTC and WebSocket are those of JavaScript (Jv),
   as are the project, the share and the user (JSON). A peer is known to
   Yjs (the origin of its updates) by an object of JavaScript of its own.

   (A port of ui/collab.js.) *)

open Brr

let v = Jstr.v
let guard = Sync.guard
let ( let* ) = Sync.( let* )
let ok = Sync.ok
let await_js = Sync.await_js

let ping_interval = 30000
let connect_timeout = 20000 (* a peer that does not connect by then is dropped *)
let chunk_size = 16 * 1024 (* bytes per data channel message *)
let high_water = 1 lsl 20 (* pause sending above this buffered amount *)
let msg_sync = 0 and msg_awareness = 1
let nobody = 0 (* the Yjs client of the files as they were when shared *)

let lib name = Cm.get name
let y () = lib "Y"
let encoding () = lib "encoding"
let decoding () = lib "decoding"
let sync_protocol () = lib "syncProtocol"
let awareness_protocol () = lib "awarenessProtocol"

let str x = Jv.to_jstr (Jv.call Jv.global "String" [| x |])
let warn l = Console.warn l
let set_timeout ms f = Jv.call Jv.global "setTimeout" [| Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined); Jv.of_int ms |]
let clear_timeout id = ignore (Jv.call Jv.global "clearTimeout" [| id |])
let callback f = Jv.callback ~arity:1 f
let callback2 f = Jv.callback ~arity:2 f
let entries iterable = Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| iterable |])
let instance_of x cls = Jv.instanceof x ~cons:cls

(* -----------------------------------------------------------
   Links
   ----------------------------------------------------------- *)
let base64url = Dropbox.base64url
let unbase64url = Mailbox.unbase64url
let random n = Dropbox.random_bytes n

let new_share () =
  let room = base64url (random 16) in
  Jv.obj [| "room", Jv.of_jstr room; "key", Jv.of_jstr (base64url (random 16)) |]

(* The page with #join=room.key: the key stays in the browser (the
   fragment is not sent to the server) *)
let share_link share =
  let url = Jv.new' (Jv.get Jv.global "URL") [| Jv.get (Jv.get Jv.global "location") "href" |] in
  Jv.set url "hash" (Jv.of_jstr (Jstr.concat [ v "join="; str (Jv.get share "room"); v "."; str (Jv.get share "key") ]));
  Jv.to_jstr (Jv.get url "href")

(* Forget the document of a share kept in this browser *)
let forget_share share : unit Fut.t =
  let fut, set = Fut.create () in
  let req = Jv.call (Jv.get Jv.global "indexedDB") "deleteDatabase"
      [| Jv.of_jstr (Jstr.append (v "texpresso-share-") (str (Jv.get share "room"))) |] in
  let settled = ref false in
  let resolve = callback (fun _ -> if not !settled then begin settled := true; set () end; Jv.undefined) in
  List.iter (fun k -> Jv.set req k resolve) [ "onsuccess"; "onerror"; "onblocked" ];
  fut

let join_re = lazy (Js.re {|^([A-Za-z0-9_-]{8,64})\.([A-Za-z0-9_-]{22})$|})
let parse_join value =
  let value = if Jv.is_none value then Jstr.empty else str value in
  match Js.exec (Lazy.force join_re) value with
  | Some m -> Jv.obj [| "room", Jv.of_jstr (Option.get (Js.group m 1)); "key", Jv.of_jstr (Option.get (Js.group m 2)) |]
  | None -> Jv.null

(* -----------------------------------------------------------
   The user, as other peers see them (name and cursor color)
   ----------------------------------------------------------- *)
let user_key = "texpresso.user"
let colors = [| "#30bced"; "#6eeb83"; "#ffbc42"; "#ee6352"; "#9ac2c9"; "#8acb88"; "#1be7ff"; "#d17ee8"; "#f7a072" |]

let set_user user = try Dom.set_item user_key (Jv.to_jstr (Jv.call Dom.json "stringify" [| user |])) with Jv.Error _ -> ()

let math_random () = Jv.to_float (Jv.call (Jv.get Jv.global "Math") "random" [||])

let get_user () =
  let user = try
      match Dom.get_item user_key with
      | Some s -> Jv.call Dom.json "parse" [| Jv.of_jstr s |]
      | None -> Jv.null
    with Jv.Error _ -> Jv.null in
  let field k = if Jv.is_none user then Jv.undefined else Jv.get user k in
  if not (Js.truthy (field "name")) || not (Js.truthy (field "color")) then begin
    let name = Printf.sprintf "Guest %d" (int_of_float (Float.floor (math_random () *. 900.)) + 100) in
    let color = colors.(int_of_float (Float.floor (math_random () *. float (Array.length colors)))) in
    let user = Jv.obj [| "name", Jv.of_string name; "color", Jv.of_string color |] in
    set_user user;
    user
  end else user

let user_state name color =
  Jv.obj [| "name", name; "color", color; "colorLight", Jv.of_jstr (Jstr.append (str color) (v "33")) |]

(* -----------------------------------------------------------
   Signalling: a WebSocket per room, messages encrypted with AES-GCM
   ----------------------------------------------------------- *)
type signaling = {
  url : Jstr.t;
  key : Jv.t; (* a promise of the CryptoKey *)
  on_message : Jv.t -> unit;
  on_open : unit -> unit;
  mutable ws : Jv.t; (* null *)
  mutable closed : bool;
  mutable delay : int;
}

let subtle () = Jv.get (Jv.get Jv.global "crypto") "subtle"
let uint8 b = Jv.new' (Jv.get Jv.global "Uint8Array") [| b |]

let rec connect_signaling s =
  if not s.closed then begin
    let ws = Jv.new' (Jv.get Jv.global "WebSocket") [| Jv.of_jstr s.url |] in
    s.ws <- ws;
    Jv.set ws "binaryType" (Jv.of_string "arraybuffer");
    let ping = ref Jv.null in
    Jv.set ws "onopen" (callback (fun _ ->
        s.delay <- 1000;
        ping := Jv.call Jv.global "setInterval" [| callback (fun _ -> ignore (Jv.call ws "send" [| Jv.of_string "ping" |]); Jv.undefined);
                                                   Jv.of_int ping_interval |];
        s.on_open ();
        Jv.undefined));
    Jv.set ws "onmessage" (callback (fun e ->
        let data = Jv.get e "data" in
        if Jv.typeof data = v "string" then Jv.undefined (* pong *)
        else begin
          let received = guard (fun () ->
              let data = uint8 data in
              let iv = Jv.call data "subarray" [| Jv.of_int 0; Jv.of_int 12 |] in
              let* key = await_js s.key in
              let* plain = await_js (Jv.call (subtle ()) "decrypt"
                                       [| Jv.obj [| "name", Jv.of_string "AES-GCM"; "iv", iv |]; key;
                                          Jv.call data "subarray" [| Jv.of_int 12 |] |]) in
              s.on_message (Jv.call Dom.json "parse" [| Jv.of_jstr (Js.decode (Tarray.of_jv (uint8 plain))) |]);
              ok ()) in
          Fut.await received (function
              | Ok () -> ()
              | Error err -> warn [ Jv.of_string "collab: dropped a signalling message:"; Jv.of_error err ]);
          Jv.undefined
        end));
    Jv.set ws "onclose" (callback (fun _ ->
        ignore (Jv.call Jv.global "clearInterval" [| !ping |]);
        if Jv.strict_equal s.ws ws && not s.closed then begin
          (* Again later, waiting longer each time *)
          ignore (set_timeout s.delay (fun () -> connect_signaling s));
          s.delay <- min (s.delay * 2) 30000
        end;
        Jv.undefined))
  end

let signaling url key on_message on_open =
  let key = Jv.call (subtle ()) "importKey"
      [| Jv.of_string "raw"; Tarray.to_jv (unbase64url key); Jv.of_string "AES-GCM"; Jv.false';
         Jv.of_list Jv.of_string [ "encrypt"; "decrypt" ] |] in
  let s = { url; key; on_message; on_open; ws = Jv.null; closed = false; delay = 1000 } in
  connect_signaling s;
  s

let signaling_open s =
  not (Jv.is_none s.ws)
  && Jv.strict_equal (Jv.get s.ws "readyState") (Jv.get (Jv.get Jv.global "WebSocket") "OPEN")

let send_signal s message : unit Fut.or_error =
  guard (fun () ->
      let iv = random 12 in
      let* key = await_js s.key in
      let plain = Js.encode (Jv.to_jstr (Jv.call Dom.json "stringify" [| message |])) in
      let* cipher = await_js (Jv.call (subtle ()) "encrypt"
                                [| Jv.obj [| "name", Jv.of_string "AES-GCM"; "iv", Tarray.to_jv iv |]; key;
                                   Tarray.to_jv plain |]) in
      let n = Jv.to_int (Jv.get cipher "byteLength") in
      let data = Tarray.create Tarray.Uint8 (12 + n) in
      ignore (Jv.call (Tarray.to_jv data) "set" [| Tarray.to_jv iv |]);
      ignore (Jv.call (Tarray.to_jv data) "set" [| uint8 cipher; Jv.of_int 12 |]);
      if signaling_open s then ignore (Jv.call s.ws "send" [| Tarray.to_jv data |]);
      ok ())

let close_signaling s =
  s.closed <- true;
  if not (Jv.is_none s.ws) then ignore (Jv.call s.ws "close" [||])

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
  id : Jv.t;
  mutable channel : Jv.t; (* null *)
  queue : Jv.t Queue.t;
  mutable received : Jv.t list; (* reversed *)
  mutable clients : Jv.t list; (* awareness client ids of this peer, in order *)
  mutable closed : bool;
  mutable ops : Jv.t; (* signalling messages, handled in order: a promise *)
  pc : Jv.t;
  mutable timeout : Jv.t;
  origin : Jv.t; (* the peer for Yjs *)
}

and provider = {
  doc : Jv.t;
  awareness : Jv.t;
  ice_servers : Jv.t;
  on_peers : int -> unit;
  pid : Jv.t;
  mutable peers : (Jv.t * peer) list; (* id → peer, in the order of a Map *)
  mutable retry : Jv.t;
  mutable signaling : signaling option;
  mutable on_update : Jv.t;
  mutable on_awareness : Jv.t;
  mutable on_unload : Jv.t;
  mutable destroyed : bool;
}

(* (the origins of the peers: Yjs gives them back with their updates) *)
let peer_mark = "__texpresso_collab_peer"
let is_peer origin = not (Jv.is_none origin) && Js.truthy (Jv.get origin peer_mark)

let sig_of p = Option.get p.signaling

let channel_open (p : peer) =
  not (Jv.is_none p.channel) && Jv.strict_equal (Jv.get p.channel "readyState") (Jv.of_string "open")

let count t = List.length (List.filter (fun (_, p) -> channel_open p) t.peers)

let concat chunks =
  match chunks with
  | [ c ] -> c
  | _ ->
    let n = List.fold_left (fun n c -> n + Jv.to_int (Jv.get c "length")) 0 chunks in
    let result = uint8 (Jv.of_int n) in
    ignore (List.fold_left (fun at c ->
        ignore (Jv.call result "set" [| c; Jv.of_int at |]); at + Jv.to_int (Jv.get c "length")) 0 chunks);
    result

let encoder () = Jv.call (encoding ()) "createEncoder" [||]
let write_var_uint enc n = ignore (Jv.call (encoding ()) "writeVarUint" [| enc; Jv.of_int n |])
let to_uint8 enc = Jv.call (encoding ()) "toUint8Array" [| enc |]

let awareness_message t clients =
  let enc = encoder () in
  write_var_uint enc msg_awareness;
  ignore (Jv.call (encoding ()) "writeVarUint8Array"
            [| enc; Jv.call (awareness_protocol ()) "encodeAwarenessUpdate" [| t.awareness; Jv.of_list Fun.id clients |] |]);
  to_uint8 enc

let rec pump (p : peer) =
  if channel_open p then
    try
      while not (Queue.is_empty p.queue) && Jv.to_float (Jv.get p.channel "bufferedAmount") < float high_water do
        ignore (Jv.call p.channel "send" [| Queue.pop p.queue |])
      done
    with Jv.Error err ->
      warn [ Jv.of_jstr (Jstr.concat [ v "collab: cannot send to "; str p.id; v ":" ]); Jv.of_error err ];
      close_peer p

and close_peer (p : peer) =
  if not p.closed then begin
    p.closed <- true;
    clear_timeout p.timeout;
    (try if not (Jv.is_none p.channel) then ignore (Jv.call p.channel "close" [||]) with Jv.Error _ -> ());
    (try ignore (Jv.call p.pc "close" [||]) with Jv.Error _ -> ());
    on_peer_close p.provider p
  end

and on_peer_close t (p : peer) =
  (match List.assoc_opt p.id t.peers with
   | Some q when q == p -> t.peers <- List.filter (fun (_, q) -> q != p) t.peers
   | _ -> ());
  let own = Jv.get t.doc "clientID" in
  let gone = List.filter (fun c -> not (Jv.strict_equal c own)) p.clients in
  if gone <> [] then
    ignore (Jv.call (awareness_protocol ()) "removeAwarenessStates" [| t.awareness; Jv.of_list Fun.id gone; p.origin |]);
  t.on_peers (count t);
  (* The connection failed, or the peer left: tell the others we are here,
     in case it is still there (a hello would close their connections) *)
  if not t.destroyed then begin
    clear_timeout t.retry;
    t.retry <- set_timeout 3000 (fun () ->
        ignore (send_signal (sig_of t) (Jv.obj [| "type", Jv.of_string "here"; "from", t.pid |])))
  end

let send_peer (p : peer) message =
  if not p.closed then begin
    let len = Jv.to_int (Jv.get message "length") in
    let at = ref 0 in
    while !at < len || !at = 0 do
      let end_ = min (!at + chunk_size) len in
      let chunk = uint8 (Jv.of_int (1 + end_ - !at)) in
      Jv.Jarray.set chunk 0 (Jv.of_int (if end_ = len then 1 else 0));
      ignore (Jv.call chunk "set" [| Jv.call message "subarray" [| Jv.of_int !at; Jv.of_int end_ |]; Jv.of_int 1 |]);
      Queue.push chunk p.queue;
      at := !at + chunk_size
    done;
    pump p
  end

let run (p : peer) op =
  let op = callback (fun _ -> Fut.to_promise ~ok:(fun () -> Jv.undefined) (guard op)) in
  let failed = callback (fun err ->
      warn [ Jv.of_jstr (Jstr.concat [ v "collab: connection to "; str p.id; v ":" ]); err ];
      close_peer p;
      Jv.undefined) in
  p.ops <- Jv.call (Jv.call p.ops "then" [| op |]) "catch" [| failed |]

let signal t to_ data =
  ignore (send_signal (sig_of t) (Jv.obj [| "type", Jv.of_string "signal"; "from", t.pid; "to", to_; "data", data |]))

let hello t = ignore (send_signal (sig_of t) (Jv.obj [| "type", Jv.of_string "hello"; "from", t.pid |]))

let on_peer_open t p =
  let enc = encoder () in
  write_var_uint enc msg_sync;
  ignore (Jv.call (sync_protocol ()) "writeSyncStep1" [| enc; t.doc |]);
  send_peer p (to_uint8 enc);
  send_peer p (awareness_message t (entries (Jv.call (Jv.call t.awareness "getStates" [||]) "keys" [||])));
  t.on_peers (count t)

let on_peer_message t (p : peer) message =
  let d = decoding () in
  let dec = Jv.call d "createDecoder" [| message |] in
  let kind = Jv.call d "readVarUint" [| dec |] in
  if Jv.strict_equal kind (Jv.of_int msg_sync) then begin
    let enc = encoder () in
    write_var_uint enc msg_sync;
    ignore (Jv.call (sync_protocol ()) "readSyncMessage" [| dec; enc; t.doc; p.origin |]);
    if Jv.to_int (Jv.call (encoding ()) "length" [| enc |]) > 1 then send_peer p (to_uint8 enc)
  end else if Jv.strict_equal kind (Jv.of_int msg_awareness) then begin
    let update = Jv.call d "readVarUint8Array" [| dec |] in
    (* The clients of this peer, to remove when it leaves *)
    let dd = Jv.call d "createDecoder" [| update |] in
    let n = ref (Jv.to_float (Jv.call d "readVarUint" [| dd |])) in
    while !n > 0. do
      let client = Jv.call d "readVarUint" [| dd |] in
      if not (List.exists (Jv.strict_equal client) p.clients) then p.clients <- p.clients @ [ client ];
      ignore (Jv.call d "readVarUint" [| dd |]);
      ignore (Jv.call d "readVarString" [| dd |]);
      n := !n -. 1.
    done;
    ignore (Jv.call (awareness_protocol ()) "applyAwarenessUpdate" [| t.awareness; update; p.origin |])
  end

let set_channel t (p : peer) channel =
  p.channel <- channel;
  Jv.set channel "binaryType" (Jv.of_string "arraybuffer");
  Jv.set channel "bufferedAmountLowThreshold" (Jv.of_int (high_water / 2));
  Jv.set channel "onopen" (callback (fun _ -> on_peer_open t p; Jv.undefined));
  Jv.set channel "onclose" (callback (fun _ -> close_peer p; Jv.undefined));
  Jv.set channel "onbufferedamountlow" (callback (fun _ -> pump p; Jv.undefined));
  Jv.set channel "onmessage" (callback (fun e ->
      let chunk = uint8 (Jv.get e "data") in
      p.received <- Jv.call chunk "subarray" [| Jv.of_int 1 |] :: p.received;
      if Jv.strict_equal (Jv.Jarray.get chunk 0) (Jv.of_int 1) then begin
        let message = concat (List.rev p.received) in
        p.received <- [];
        on_peer_message t p message
      end;
      Jv.undefined))

let to_json x = Jv.call x "toJSON" [||]

let new_peer t id initiator =
  let pc = Jv.new' (Jv.get Jv.global "RTCPeerConnection") [| Jv.obj [| "iceServers", t.ice_servers |] |] in
  let origin = Jv.obj [| peer_mark, Jv.true'; "id", id |] in
  let p = { provider = t; id; channel = Jv.null; queue = Queue.create (); received = []; clients = []; closed = false;
            ops = Jv.call (Jv.get Jv.global "Promise") "resolve" [||]; pc; timeout = Jv.null; origin } in
  p.timeout <- set_timeout connect_timeout (fun () -> if not (channel_open p) then close_peer p);
  Jv.set pc "onicecandidate" (callback (fun e ->
      let candidate = Jv.get e "candidate" in
      if Js.truthy candidate then signal t id (Jv.obj [| "candidate", to_json candidate |]);
      Jv.undefined));
  Jv.set pc "onconnectionstatechange" (callback (fun _ ->
      let s = Jv.get pc "connectionState" in
      if Jv.strict_equal s (Jv.of_string "failed") || Jv.strict_equal s (Jv.of_string "closed") then close_peer p;
      Jv.undefined));
  if initiator then begin
    set_channel t p (Jv.call pc "createDataChannel" [| Jv.of_string "yjs"; Jv.obj [| "ordered", Jv.true' |] |]);
    run p (fun () ->
        let* offer = await_js (Jv.call pc "createOffer" [||]) in
        let* _ = await_js (Jv.call pc "setLocalDescription" [| offer |]) in
        signal t id (Jv.obj [| "sdp", to_json (Jv.get pc "localDescription") |]);
        ok ())
  end else
    Jv.set pc "ondatachannel" (callback (fun e -> set_channel t p (Jv.get e "channel"); Jv.undefined));
  p

let on_peer_signal (p : peer) data =
  let sdp = Jv.get data "sdp" and candidate = Jv.get data "candidate" in
  let pc = p.pc in
  run p (fun () ->
      if Js.truthy sdp then begin
        let* _ = await_js (Jv.call pc "setRemoteDescription" [| sdp |]) in
        if Jv.strict_equal (Jv.get sdp "type") (Jv.of_string "offer") then begin
          let* answer = await_js (Jv.call pc "createAnswer" [||]) in
          let* _ = await_js (Jv.call pc "setLocalDescription" [| answer |]) in
          signal p.provider p.id (Jv.obj [| "sdp", to_json (Jv.get pc "localDescription") |]);
          ok ()
        end else ok ()
      end else if Js.truthy candidate then
        let* _ = await_js (Jv.call pc "addIceCandidate" [| candidate |]) in
        ok ()
      else ok ())

let connect_to t id initiator =
  let p = new_peer t id initiator in
  (* (Map.set: in place when there) *)
  if List.mem_assoc id t.peers then t.peers <- List.map (fun (k, q) -> if Jv.strict_equal k id then k, p else k, q) t.peers
  else t.peers <- t.peers @ [ id, p ];
  p

let find_peer t id = List.find_map (fun (k, p) -> if Jv.strict_equal k id then Some p else None) t.peers

let on_signal t m =
  let ty = Jv.get m "type" and from = Jv.get m "from" and to_ = Jv.get m "to" and data = Jv.get m "data" in
  let is s = Jv.strict_equal ty (Jv.of_string s) in
  if not (not (Js.truthy from) || Jv.strict_equal from t.pid || (Js.truthy to_ && not (Jv.strict_equal to_ t.pid)))
  then begin
    let peer = find_peer t from in
    if is "hello" || is "here" then begin
      let go = match peer with
        | Some p when not p.closed ->
          (* It started again: forget the former connection *)
          if is "hello" then (close_peer p; true) else false
        | _ -> true in
      if go then
        if Js.less t.pid from then ignore (connect_to t from true)
        else ignore (send_signal (sig_of t) (Jv.obj [| "type", Jv.of_string "here"; "from", t.pid; "to", from |]))
    end else if is "signal" then begin
      let sdp = Jv.get data "sdp" in
      let peer = match peer with
        | None when not (Jv.is_none sdp) && Jv.strict_equal (Jv.get sdp "type") (Jv.of_string "offer") ->
          Some (connect_to t from false)
        | p -> p in
      Option.iter (fun p -> on_peer_signal p data) peer
    end else if is "bye" then Option.iter close_peer peer
  end

let window_listen meth ev f = ignore (Jv.call Jv.global meth [| Jv.of_string ev; f |])

let create_provider doc awareness ~room ~key ~signaling:url ~ice_servers ~on_peers =
  let t = { doc; awareness; ice_servers; on_peers; pid = Jv.of_jstr (base64url (random 9)); peers = [];
            retry = Jv.null; signaling = None; on_update = Jv.undefined; on_awareness = Jv.undefined;
            on_unload = Jv.undefined; destroyed = false } in
  t.signaling <- Some (signaling (Jstr.append (str url) (str room)) (str key) (fun m -> on_signal t m) (fun () -> hello t));
  let broadcast message = List.iter (fun (_, p) -> if channel_open p then send_peer p message) t.peers in
  t.on_update <- callback2 (fun update origin ->
      if not (is_peer origin) then begin (* from a peer: it has it *)
        let enc = encoder () in
        write_var_uint enc msg_sync;
        ignore (Jv.call (sync_protocol ()) "writeUpdate" [| enc; update |]);
        broadcast (to_uint8 enc)
      end;
      Jv.undefined);
  t.on_awareness <- callback2 (fun changes origin ->
      if not (is_peer origin) then begin
        let l k = entries (Jv.get changes k) in
        broadcast (awareness_message t (l "added" @ l "updated" @ l "removed"))
      end;
      Jv.undefined);
  ignore (Jv.call doc "on" [| Jv.of_string "update"; t.on_update |]);
  ignore (Jv.call awareness "on" [| Jv.of_string "update"; t.on_awareness |]);
  t.on_unload <- callback (fun _ ->
      ignore (Jv.call (awareness_protocol ()) "removeAwarenessStates"
                [| awareness; Jv.of_list Fun.id [ Jv.get doc "clientID" ]; Jv.of_string "unload" |]);
      Jv.undefined);
  window_listen "addEventListener" "pagehide" t.on_unload;
  t

let destroy_provider t : unit Fut.or_error =
  t.destroyed <- true;
  clear_timeout t.retry;
  ignore (Jv.apply t.on_unload [||]); (* the others remove our cursor *)
  ignore (Jv.call t.doc "off" [| Jv.of_string "update"; t.on_update |]);
  ignore (Jv.call t.awareness "off" [| Jv.of_string "update"; t.on_awareness |]);
  window_listen "removeEventListener" "pagehide" t.on_unload;
  Fut.bind (send_signal (sig_of t) (Jv.obj [| "type", Jv.of_string "bye"; "from", t.pid |])) (fun _ ->
      guard (fun () ->
          close_signaling (sig_of t);
          List.iter (fun (_, p) -> close_peer p) t.peers;
          ok ()))

(* -----------------------------------------------------------
   A shared project: the project and its Yjs document, kept the same
   ----------------------------------------------------------- *)
let same_bytes a b =
  let n = Jv.to_int (Jv.get a "length") in
  n = Jv.to_int (Jv.get b "length")
  && (let rec from i = i >= n || (Jv.strict_equal (Jv.Jarray.get a i) (Jv.Jarray.get b i) && from (i + 1)) in from 0)

(* Change a Y.Text into a text, by replacing only what differs *)
let set_text ytext text =
  let old = Jv.to_jstr (Jv.call ytext "toString" [||]) in
  if not (Jstr.equal old text) then begin
    let lo = Jstr.length old and lt = Jstr.length text in
    let code s i = Js.Str.code_at s i in
    let start = ref 0 in
    while !start < lo && !start < lt && code old !start = code text !start do incr start done;
    let start = !start in
    let end_ = ref 0 in
    while !end_ < lo - start && !end_ < lt - start && code old (lo - 1 - !end_) = code text (lt - 1 - !end_) do incr end_ done;
    let end_ = !end_ in
    ignore (Jv.call (Jv.get ytext "doc") "transact" [| callback (fun _ ->
        ignore (Jv.call ytext "delete" [| Jv.of_int start; Jv.of_int (lo - start - end_) |]);
        ignore (Jv.call ytext "insert" [| Jv.of_int start; Jv.of_jstr (Jstr.slice ~start ~stop:(lt - end_) text) |]);
        Jv.undefined) |])
  end

type shared = {
  project : Jv.t;
  share : Jv.t;
  is_open : Jstr.t -> bool;
  signaling_url : Jv.t;
  ice_servers : Jv.t;
  shared_on_peers : int -> unit;
  on_name : Jv.t -> unit;
  on_bundle : Jstr.t -> unit;
  on_engine : Jv.t -> unit;
  sdoc : Jv.t;
  files : Jv.t;
  meta : Jv.t;
  sawareness : Jv.t;
  undo_managers : Jv.t Js.Tbl.t; (* path → Y.UndoManager *)
  (* The users of the clients seen since the page was opened, kept when
     they leave: client → { name, color } (see authors.ml), a Map *)
  authors : Jv.t;
  mutable provider : provider option;
  mutable applying : bool; (* changes from the document are put in the project *)
  mutable persistence : Jv.t;
  mutable mailbox : Mailbox.t option;
  mutable sdestroyed : bool;
}

let project_files t = Jv.get t.project "files"
let get_file t path = Jv.call (project_files t) "get" [| Jv.of_jstr path |]
let y_text () = Jv.get (y ()) "Text"
let is_ytext x = instance_of x (y_text ())
let transact t f = ignore (Jv.call t.sdoc "transact" [| callback (fun _ -> f (); Jv.undefined) |])
let meta_get t k = Jv.call t.meta "get" [| Jv.of_string k |]
let meta_set t k x = ignore (Jv.call t.meta "set" [| Jv.of_string k; x |])
let states t = entries (Jv.call t.sawareness "getStates" [||])

let can_keep t = t.mailbox <> None
let kept t = match t.mailbox with Some m -> if Jv.is_none m.state then Jv.null else m.state | None -> Jv.null
let no_mailbox k = Jv.throw ~name:(v "TypeError") (Jstr.concat [ v "Cannot read properties of null (reading '"; v k; v "')" ])
let keep t = match t.mailbox with Some m -> Mailbox.keep m | None -> no_mailbox "keep"
let stop_keeping t = match t.mailbox with Some m -> Mailbox.stop m | None -> no_mailbox "stop"
let peers t = match t.provider with Some p -> count p | None -> 0

(* A file of the project into the document *)
let put_file t path =
  let data = get_file t path in
  if not (Js.truthy data) then ignore (Jv.call t.files "delete" [| Jv.of_jstr path |])
  else begin
    let value = Jv.call t.files "get" [| Jv.of_jstr path |] in
    if Project.is_text path data then begin
      let text = Project.decode_text (Tarray.of_jv data) in
      if is_ytext value then set_text value text
      else ignore (Jv.call t.files "set" [| Jv.of_jstr path; Jv.new' (y_text ()) [| Jv.of_jstr text |] |])
    end else if not (instance_of value (Jv.get Jv.global "Uint8Array") && same_bytes value data) then
      ignore (Jv.call t.files "set" [| Jv.of_jstr path; data |])
  end

let on_local t change =
  let list k = let x = Jv.get change k in if Jv.is_undefined x then [] else entries x in
  let main = Jv.get change "main" in
  transact t (fun () ->
      List.iter (fun path -> ignore (Jv.call t.files "delete" [| path |])) (list "remove");
      List.iter (fun path -> put_file t (str path)) (list "put");
      if not (Jv.is_undefined main) then meta_set t "main" main)

let set_name t name = meta_set t "name" name
let set_bundle t bundle = meta_set t "bundle" bundle
let set_engine t engine = meta_set t "engine" engine

let on_remote_meta t =
  t.applying <- true;
  Fun.protect ~finally:(fun () -> t.applying <- false) (fun () ->
      let main = meta_get t "main" in
      let pmain = Jv.get t.project "main" in
      if not (Jv.is_undefined main) && not (Jv.strict_equal main pmain)
         && (Jv.is_null main || Jv.to_bool (Jv.call (project_files t) "has" [| main |])) then
        ignore (Jv.call t.project "setMain" [| main |]);
      let name = meta_get t "name" in
      if Js.truthy name && not (Jv.strict_equal name (Jv.get t.project "name")) then t.on_name name;
      (* Once the document has come (with a name): shared before bundles
         had names, it has none *)
      let bundle = Project.bundle_name (meta_get t "bundle") in
      let same_bundle = Jv.strict_equal (Jv.of_jstr bundle) (Jv.get t.project "bundle") in
      if Js.truthy name && not same_bundle then t.on_bundle bundle;
      (* (none: shared before there was a choice, XeLaTeX) *)
      let engine = Project.engine_name (meta_get t "engine") in
      if Js.truthy name && same_bundle && not (Jv.strict_equal engine (Jv.get t.project "engine")) then t.on_engine engine)

let apply t paths =
  if paths <> [] then begin
    let put = ref [] in
    t.applying <- true;
    Fun.protect ~finally:(fun () -> t.applying <- false) (fun () ->
        List.iter (fun path ->
            let value = Jv.call t.files "get" [| path |] in
            if Jv.is_undefined value then begin
              if Jv.to_bool (Jv.call (project_files t) "has" [| path |]) then
                ignore (Jv.call t.project "remove" [| path |])
            end else begin
              ignore (Jv.call t.project "put" [| path; (if is_ytext value then Jv.call value "toString" [||] else value);
                                                  Jv.obj [| "silent", Jv.true' |] |]);
              put := path :: !put
            end) paths;
        if !put <> [] then ignore (Jv.call t.project "notify" [| Jv.obj [| "put", Jv.of_list Fun.id (List.rev !put) |] |]));
    (* The main file may have come before its file *)
    on_remote_meta t
  end

let same t path value =
  let data = get_file t path in
  Js.truthy data
  && (if is_ytext value then same_bytes (Tarray.to_jv (Js.encode (Jv.to_jstr (Jv.call value "toString" [||])))) data
      else same_bytes value data)

(* The project like the document. Files only in the project (added while
   the document could not be saved) go in the document. *)
let pull t =
  let changed = List.filter_map (fun e ->
      let path = Jv.Jarray.get e 0 in
      if same t (str path) (Jv.Jarray.get e 1) then None else Some path) (entries t.files) in
  apply t changed;
  let extra = List.filter (fun p -> not (Jv.to_bool (Jv.call t.files "has" [| p |])))
      (entries (Jv.call (project_files t) "keys" [||])) in
  if extra <> [] then transact t (fun () -> List.iter (fun p -> put_file t (str p)) extra);
  on_remote_meta t

let on_remote t events =
  let paths = ref [] and replaced = ref [] in
  let add l x = if not (List.exists (Jv.strict_equal x) !l) then l := x :: !l in
  List.iter (fun event ->
      if Jv.strict_equal (Jv.get event "target") t.files then
        List.iter (fun key -> add paths key; add replaced key)
          (entries (Jv.call (Jv.get (Jv.get event "changes") "keys") "keys" [||]))
      else begin
        let first = Jv.Jarray.get (Jv.get event "path") 0 in
        if Jv.typeof first = v "string" then add paths first
      end) (entries events);
  (* The open file gets the edits of its text in the editor *)
  apply t (List.filter (fun p -> List.exists (Jv.strict_equal p) !replaced || not (t.is_open (str p))) (List.rev !paths))

(* Load the document, then put in it the project's files if seed (the
   first time it is shared), else make the project like it *)
let start t ~seed : unit Fut.or_error =
  let* _ = await_js (Jv.get t.persistence "whenSynced") in
  if seed then begin
    (* The files as they are when shared were written by nobody: their
       text is not marked as the sharer's (see authors.ml) *)
    let own = Jv.get t.sdoc "clientID" in
    Jv.set t.sdoc "clientID" (Jv.of_int nobody);
    transact t (fun () ->
        List.iter (fun path -> put_file t (str path)) (entries (Jv.call (project_files t) "keys" [||]));
        List.iter (fun k -> meta_set t k (Jv.get t.project k)) [ "main"; "name"; "bundle"; "engine" ]);
    Jv.set t.sdoc "clientID" own
  end else pull t;
  ignore (Jv.call t.files "observeDeep" [| callback2 (fun events txn ->
      if not (Js.truthy (Jv.get txn "local")) then on_remote t events; Jv.undefined) |]);
  ignore (Jv.call t.meta "observe" [| callback2 (fun _ txn ->
      if not (Js.truthy (Jv.get txn "local")) then on_remote_meta t; Jv.undefined) |]);
  ignore (Jv.call t.project "onChange" [| callback (fun change ->
      if not (t.applying || t.sdestroyed) then on_local t change; Jv.undefined) |]);
  ok ()

let connect t =
  if t.provider = None then begin
    Option.iter (fun m -> ignore (Mailbox.start m)) t.mailbox;
    t.provider <- Some (create_provider t.sdoc t.sawareness ~room:(Jv.get t.share "room") ~key:(Jv.get t.share "key")
                          ~signaling:t.signaling_url ~ice_servers:t.ice_servers
                          ~on_peers:(fun count ->
                              (* The others left: the mailbox stores after a pause *)
                              if count = 0 then Option.iter Mailbox.alone t.mailbox;
                              t.shared_on_peers count))
  end

(* The users here, this one first: [{ name, color, self }] *)
let users t =
  let own = Jv.get t.sdoc "clientID" in
  let users = List.filter_map (fun e ->
      let state = Jv.Jarray.get e 1 in
      let user = Jv.get state "user" in
      if Js.truthy user then begin
        let self = Jv.strict_equal (Jv.Jarray.get e 0) own in
        Some (self, Js.merge user (Jv.obj [| "self", Jv.of_bool self |]))
      end else None) (states t) in
  List.map snd (List.stable_sort (fun (a, _) (b, _) -> compare b a) users)

let set_user_name t name =
  let user = Js.merge (get_user ()) (Jv.obj [| "name", name |]) in
  set_user user;
  ignore (Jv.call t.sawareness "setLocalStateField" [| Jv.of_string "user"; user_state name (Jv.get user "color") |])

let text t path =
  let value = Jv.call t.files "get" [| Jv.of_jstr path |] in
  if is_ytext value then value else Jv.null

let undo_manager t path =
  let ytext = text t path in
  let manager = Js.Tbl.find_opt t.undo_managers path in
  match manager with
  | Some m when Jv.strict_equal (Jv.Jarray.get (Jv.get m "scope") 0) ytext -> m
  | _ ->
    Option.iter (fun m -> ignore (Jv.call m "destroy" [||])) manager;
    let m = Jv.new' (Jv.get (y ()) "UndoManager") [| ytext |] in
    Js.Tbl.replace t.undo_managers path m;
    m

let flush_mailbox t = match t.mailbox with Some m -> Fut.map (Result.map ignore) (Mailbox.flush m) | None -> ok ()

let destroy t : unit Fut.or_error =
  t.sdestroyed <- true;
  let* () = flush_mailbox t in
  Option.iter Mailbox.destroy t.mailbox;
  let* () = match t.provider with Some p -> destroy_provider p | None -> ok () in
  t.provider <- None;
  Js.Tbl.iter (fun _ m -> ignore (Jv.call m "destroy" [||])) t.undo_managers;
  let* _ = await_js (Jv.call t.persistence "destroy" [||]) in
  ignore (Jv.call t.sdoc "destroy" [||]);
  ok ()

(* Stop sharing: forget the document (the project keeps its files) *)
let clear t : unit Fut.or_error =
  t.sdestroyed <- true;
  let* () = flush_mailbox t in
  Option.iter (fun m -> Mailbox.destroy m; Mailbox.forget m) t.mailbox;
  let* () = match t.provider with Some p -> destroy_provider p | None -> ok () in
  t.provider <- None;
  let* _ = await_js (Jv.call t.persistence "clearData" [||]) in
  ignore (Jv.call t.sdoc "destroy" [||]);
  ok ()

(* isOpen path: the file is in the editor, bound to its Y.Text (whose
   changes the editor receives itself); on_name, on_bundle, on_engine:
   another peer renamed the project, or changed its bundle or its engine;
   mailbox: the addresses of the mailboxes, that of new rooms first (see
   mailbox.ml), or none; on_kept state when the room is kept or not,
   on_away users when changes of others were read there *)
let create project share ~is_open ~signaling ~ice_servers ~on_peers ~on_name ~on_bundle ~on_engine ~mailbox ~on_kept
    ~on_away =
  let doc = Jv.new' (Jv.get (y ()) "Doc") [||] in
  let awareness = Jv.new' (Jv.get (awareness_protocol ()) "Awareness") [| doc |] in
  let authors = Jv.new' (Jv.get Jv.global "Map") [||] in
  let t = {
    project; share; is_open; signaling_url = signaling; ice_servers; shared_on_peers = on_peers; on_name; on_bundle;
    on_engine; sdoc = doc; files = Jv.call doc "getMap" [| Jv.of_string "files" |];
    meta = Jv.call doc "getMap" [| Jv.of_string "meta" |]; sawareness = awareness; undo_managers = Js.Tbl.create 4;
    authors; provider = None; applying = false; persistence = Jv.undefined; mailbox = None; sdestroyed = false } in
  ignore (Jv.call awareness "on" [| Jv.of_string "change"; callback (fun _ ->
      List.iter (fun e ->
          let user = Jv.get (Jv.Jarray.get e 1) "user" in
          if Js.truthy user then ignore (Jv.call authors "set" [| Jv.Jarray.get e 0; user |])) (states t);
      Jv.undefined) |]);
  let persistence = Jv.new' (lib "IndexeddbPersistence")
      [| Jv.of_jstr (Jstr.append (v "texpresso-share-") (str (Jv.get share "room"))); doc |] in
  t.persistence <- persistence;
  let user = get_user () in
  ignore (Jv.call awareness "setLocalStateField"
            [| Jv.of_string "user"; user_state (Jv.get user "name") (Jv.get user "color") |]);
  if mailbox <> [] then
    t.mailbox <- Some (Mailbox.create mailbox share doc
                         ~user:(fun () -> let u = get_user () in
                                 Jv.obj [| "name", Jv.get u "name"; "color", Jv.get u "color" |])
                         ~author_of:(fun client -> Jv.call authors "get" [| client |])
                         ~peers:(fun () -> peers t)
                         ~on_state:(fun state ->
                             ignore (Jv.call awareness "setLocalStateField" [| Jv.of_string "kept"; Jv.of_bool (Js.truthy state) |]);
                             on_kept state)
                         ~on_away:(fun users away ->
                             List.iter (fun e -> ignore (Jv.call authors "set" [| Jv.Jarray.get e 0; Jv.Jarray.get e 1 |]))
                               (entries away);
                             on_away users));
  (* Another peer keeps the room, or stopped: read it *)
  let others_kept = ref false in
  ignore (Jv.call awareness "on" [| Jv.of_string "change"; callback (fun _ ->
      let own = Jv.get doc "clientID" in
      let kept = List.exists (fun e ->
          Js.truthy (Jv.get (Jv.Jarray.get e 1) "kept") && not (Jv.strict_equal (Jv.Jarray.get e 0) own)) (states t) in
      (match t.mailbox with
       | Some m when kept <> !others_kept && kept <> Js.truthy m.state -> ignore (Mailbox.refresh m)
       | _ -> ());
      others_kept := kept;
      Jv.undefined) |]);
  t

let exports =
  let promise f = Fut.to_promise ~ok:(fun () -> Jv.undefined) (guard f) in
  let unit f = Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined) in
  Jv.obj [|
    "newShare", Jv.callback ~arity:1 (fun _ -> new_share ());
    "shareLink", Jv.callback ~arity:1 (fun s -> Jv.of_jstr (share_link s));
    "forgetShare", Jv.callback ~arity:1 (fun s -> Fut.to_promise ~ok:(fun () -> Jv.undefined) (Fut.map (fun () -> Ok ()) (forget_share s)));
    "parseJoin", Jv.callback ~arity:1 parse_join;
    "getUser", Jv.callback ~arity:1 (fun _ -> get_user ());
    "setUser", Jv.callback ~arity:1 (fun u -> set_user u; Jv.undefined);
    "Provider", Jv.callback ~arity:3 (fun doc awareness o ->
        let f k = Jv.get o k in
        let on_peers = f "onPeers" in
        let t = create_provider doc awareness ~room:(f "room") ~key:(f "key") ~signaling:(f "signaling")
            ~ice_servers:(f "iceServers")
            ~on_peers:(fun n -> if not (Jv.is_undefined on_peers) then ignore (Jv.apply on_peers [| Jv.of_int n |])) in
        let o = Jv.obj [| "_ml", Jv.repr t; "id", t.pid; "destroy", Jv.callback ~arity:1 (fun _ -> promise (fun () -> destroy_provider t)) |] in
        Js.getter o "count" (fun () -> Jv.of_int (count t));
        o);
    "Shared", Jv.callback ~arity:3 (fun project share o ->
        let f k = Jv.get o k in
        let cb k = let g = f k in fun args -> if Jv.is_undefined g then () else ignore (Jv.apply g args) in
        let mailbox = f "mailbox" in
        let t = create project share
            ~is_open:(fun path -> Js.truthy (Jv.apply (f "isOpen") [| Jv.of_jstr path |]))
            ~signaling:(f "signaling") ~ice_servers:(f "iceServers")
            ~on_peers:(fun n -> cb "onPeers" [| Jv.of_int n |])
            ~on_name:(fun n -> cb "onName" [| n |])
            ~on_bundle:(fun b -> cb "onBundle" [| Jv.of_jstr b |])
            ~on_engine:(fun e -> cb "onEngine" [| e |])
            ~mailbox:(if Jv.is_undefined mailbox then [] else List.map str (entries mailbox))
            ~on_kept:(fun s -> cb "onKept" [| s |])
            ~on_away:(fun users -> cb "onAway" [| Jv.of_list Fun.id users |]) in
        let o = Jv.obj [|
            "_ml", Jv.repr t;
            "project", project; "share", share; "doc", t.sdoc; "files", t.files; "meta", t.meta;
            "awareness", t.sawareness; "authors", t.authors;
            "keep", Jv.callback ~arity:1 (fun _ -> Fut.to_promise ~ok:Fun.id (keep t)); (* (throws without a mailbox) *)
            "stopKeeping", Jv.callback ~arity:1 (fun _ -> Fut.to_promise ~ok:Fun.id (stop_keeping t));
            "start", Jv.callback ~arity:1 (fun seed -> promise (fun () -> start t ~seed:(Js.truthy seed)));
            "connect", unit (fun () -> connect t);
            "users", Jv.callback ~arity:1 (fun _ -> Jv.of_list Fun.id (users t));
            "setUserName", Jv.callback ~arity:1 (fun n -> set_user_name t n; Jv.undefined);
            "text", Jv.callback ~arity:1 (fun p -> text t (str p));
            "undoManager", Jv.callback ~arity:1 (fun p -> undo_manager t (str p));
            "putFile", Jv.callback ~arity:1 (fun p -> put_file t (str p); Jv.undefined);
            "onLocal", Jv.callback ~arity:1 (fun c -> on_local t c; Jv.undefined);
            "setName", Jv.callback ~arity:1 (fun n -> set_name t n; Jv.undefined);
            "setBundle", Jv.callback ~arity:1 (fun b -> set_bundle t b; Jv.undefined);
            "setEngine", Jv.callback ~arity:1 (fun e -> set_engine t e; Jv.undefined);
            "pull", unit (fun () -> pull t);
            "onRemoteMeta", unit (fun () -> on_remote_meta t);
            "destroy", Jv.callback ~arity:1 (fun _ -> promise (fun () -> destroy t));
            "clear", Jv.callback ~arity:1 (fun _ -> promise (fun () -> clear t));
          |] in
        Js.getter o "canKeep" (fun () -> Jv.of_bool (can_keep t));
        Js.getter o "kept" (fun () -> kept t);
        Js.getter o "peers" (fun () -> Jv.of_int (peers t));
        o);
  |]
