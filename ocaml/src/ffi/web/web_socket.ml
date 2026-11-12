(* (see web_socket.mli) *)

open Brr

type t = Jv.t

let callback f = Jv.callback ~arity:1 f
let create url =
  let ws = Jv.new' (Jv.get Jv.global "WebSocket") [| Jv.of_jstr url |] in
  Jv.set ws "binaryType" (Jv.of_string "arraybuffer");
  ws
let is_open ws = Jv.strict_equal (Jv.get ws "readyState") (Jv.get (Jv.get Jv.global "WebSocket") "OPEN")
let on_open ws f = Jv.set ws "onopen" (callback (fun _ -> f (); Jv.undefined))
let on_close ws f = Jv.set ws "onclose" (callback (fun _ -> f (); Jv.undefined))
let on_message ws f =
  Jv.set ws "onmessage" (callback (fun e ->
      let data = Jv.get e "data" in
      if Js.Str.equal (Jv.typeof data) (Jstr.v "string") then f (`Text (Jv.to_jstr data))
      else f (`Binary (Tarray.of_jv (Jv.new' (Jv.get Jv.global "Uint8Array") [| data |])));
      Jv.undefined))
let send_text ws s = ignore (Jv.call ws "send" [| Jv.of_jstr s |])
let send_bytes ws b = ignore (Jv.call ws "send" [| Tarray.to_jv b |])
let close ws = ignore (Jv.call ws "close" [||])
