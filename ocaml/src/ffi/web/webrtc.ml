(* (see webrtc.mli) *)

open Brr

let callback f = Jv.callback ~arity:1 f
let await f = try Js.await_js (f ()) with Jv.Error e -> Fut.return (Error e)
let unit f = Fut.map (Result.map ignore) (await f)
let uint8 data = Tarray.of_jv (Jv.new' (Jv.get Jv.global "Uint8Array") [| data |])

module Ice_servers = struct
  type t = Jv.t
  let of_jv x = x
end

module Description = struct
  type t = Jv.t
  let is_offer d = Jv.strict_equal (Jv.get d "type") (Jv.of_string "offer")
  let to_jv d = d
  let of_jv d = d
end

module Candidate = struct
  type t = Jv.t
  let to_jv c = c
  let of_jv c = c
end

let to_json x = Jv.call x "toJSON" [||]

module Data_channel = struct
  type t = Jv.t
  let setup c ~low_threshold ~on_open ~on_close ~on_low ~on_message =
    Jv.set c "binaryType" (Jv.of_string "arraybuffer");
    Jv.set c "bufferedAmountLowThreshold" (Jv.of_int low_threshold);
    Jv.set c "onopen" (callback (fun _ -> on_open (); Jv.undefined));
    Jv.set c "onclose" (callback (fun _ -> on_close (); Jv.undefined));
    Jv.set c "onbufferedamountlow" (callback (fun _ -> on_low (); Jv.undefined));
    Jv.set c "onmessage" (callback (fun e -> on_message (uint8 (Jv.get e "data")); Jv.undefined))
  let is_open c = Jv.strict_equal (Jv.get c "readyState") (Jv.of_string "open")
  let buffered_amount c = Jv.to_float (Jv.get c "bufferedAmount")
  let send c b = try ignore (Jv.call c "send" [| Tarray.to_jv b |]); Ok () with Jv.Error e -> Error e
  let close c = try ignore (Jv.call c "close" [||]) with Jv.Error _ -> ()
end

module Peer_connection = struct
  type t = Jv.t
  let create ~ice_servers = Jv.new' (Jv.get Jv.global "RTCPeerConnection") [| Jv.obj [| "iceServers", ice_servers |] |]
  let on_ice_candidate pc f =
    Jv.set pc "onicecandidate" (callback (fun e ->
        let candidate = Jv.get e "candidate" in
        if Js.truthy candidate then f (to_json candidate);
        Jv.undefined))
  let on_connection_state_change pc f =
    Jv.set pc "onconnectionstatechange" (callback (fun _ -> f (Jv.to_jstr (Jv.get pc "connectionState")); Jv.undefined))
  let on_data_channel pc f = Jv.set pc "ondatachannel" (callback (fun e -> f (Jv.get e "channel"); Jv.undefined))
  let create_data_channel pc label ~ordered =
    Jv.call pc "createDataChannel" [| Jv.of_jstr label; Jv.obj [| "ordered", Jv.of_bool ordered |] |]
  let create_offer pc = await (fun () -> Jv.call pc "createOffer" [||])
  let create_answer pc = await (fun () -> Jv.call pc "createAnswer" [||])
  let set_local_description pc d = unit (fun () -> Jv.call pc "setLocalDescription" [| d |])
  let set_remote_description pc d = unit (fun () -> Jv.call pc "setRemoteDescription" [| d |])
  let add_ice_candidate pc c = unit (fun () -> Jv.call pc "addIceCandidate" [| c |])
  let local_description pc = to_json (Jv.get pc "localDescription")
  let close pc = try ignore (Jv.call pc "close" [||]) with Jv.Error _ -> ()
end
