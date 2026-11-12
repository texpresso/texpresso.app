(* (see uint8.mli) *)

let index_of (a : Brr.Tarray.uint8) byte ~from =
  Jv.to_int (Jv.call (Brr.Tarray.to_jv a) "indexOf" [| Jv.of_int byte; Jv.of_int from |])

external set : Brr.Tarray.uint8 -> int -> int -> unit = "caml_js_set"
