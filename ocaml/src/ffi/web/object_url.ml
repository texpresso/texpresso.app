(* The addresses of blobs (see object_url.mli) *)

let url () = Jv.get Jv.global "URL"
let create x = Jv.to_jstr (Jv.call (url ()) "createObjectURL" [| x |])
let of_bytes b = create (Jv.new' (Jv.get Jv.global "Blob") [| Jv.of_list Brr.Tarray.to_jv [ b ] |])
let of_blob b = create (Brr.Blob.to_jv b)
let revoke u = ignore (Jv.call (url ()) "revokeObjectURL" [| Jv.of_jstr u |])
