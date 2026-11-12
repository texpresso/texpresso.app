(* The random values and digests of the browser *)

open Brr

let crypto () = Jv.get Jv.global "crypto"

let random_uuid () =
  let crypto = crypto () in
  if Js.truthy crypto && Js.truthy (Jv.get crypto "randomUUID") then Some (Jv.to_jstr (Jv.call crypto "randomUUID" [||]))
  else None

let random_bytes n = Tarray.of_jv (Jv.call (crypto ()) "getRandomValues" [| Tarray.to_jv (Tarray.create Tarray.Uint8 n) |])

let sha256 (bytes : Tarray.uint8) : Tarray.Buffer.t Fut.or_error =
  try
    Fut.of_promise ~ok:Tarray.Buffer.of_jv
      (Jv.call (Jv.get (crypto ()) "subtle") "digest" [| Jv.of_string "SHA-256"; Tarray.to_jv bytes |])
  with Jv.Error e -> Fut.return (Error e)
