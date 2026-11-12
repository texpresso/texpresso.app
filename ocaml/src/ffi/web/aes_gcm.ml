(* AES-GCM parameters *)

let params ~iv =
  Brr_webcrypto.Crypto_algo.of_jv (Jv.obj [| "name", Jv.of_string "AES-GCM"; "iv", Brr.Tarray.to_jv iv |])
