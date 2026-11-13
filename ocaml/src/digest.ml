(* (see digest.mli) *)

let ( let* ) = Fut_result.( let* )

let digest algo (bytes : Brr.Tarray.uint8) =
  let open Brr_webcrypto in
  let* d = Fut_result.guard (fun () -> Subtle_crypto.digest (Crypto.subtle Crypto.crypto) (Crypto_algo.v (Jstr.v algo)) bytes) in
  Fut_result.ok (Jstr.v (Uint8.hex (Brr.Tarray.of_buffer Brr.Tarray.Uint8 d)))

(* bytes → hex, per algorithm *)
let cached () : (Brr.Tarray.uint8, Jstr.t) Weak_map.t Lazy.t = lazy (Weak_map.create ())
let memo table f bytes =
  let table = Lazy.force table in
  match Weak_map.find_opt table bytes with
  | Some h when not (Jstr.is_empty h) -> Fut_result.ok h
  | _ -> let* h = f bytes in Weak_map.replace table bytes h; Fut_result.ok h

let sha256s = cached ()
let sha256 bytes = memo sha256s (digest "SHA-256") bytes

let sha1s = cached ()
let git_blob_sha1 bytes =
  memo sha1s (fun bytes ->
      let head = Js.encode (Jstr.v (Printf.sprintf "blob %d\000" (Brr.Tarray.length bytes))) in
      digest "SHA-1" (Uint8.concat [ head; bytes ])) bytes
