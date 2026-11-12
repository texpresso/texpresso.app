(* (see uint8.mli) *)

let index_of (a : Brr.Tarray.uint8) byte ~from =
  Jv.to_int (Jv.call (Brr.Tarray.to_jv a) "indexOf" [| Jv.of_int byte; Jv.of_int from |])

external set : Brr.Tarray.uint8 -> int -> int -> unit = "caml_js_set"

let includes (a : Brr.Tarray.uint8) b = Jv.to_bool (Jv.call (Brr.Tarray.to_jv a) "includes" [| Jv.of_int b |])

let to_blob ?type' parts =
  let init = match type' with Some t -> [| Jv.obj [| "type", Jv.of_jstr t |] |] | None -> [||] in
  Brr.Blob.of_jv (Jv.new' (Jv.get Jv.global "Blob") (Array.append [| Jv.of_list Brr.Tarray.to_jv parts |] init))
