(* (see words.mli) *)

let of_bytes b n =
  Brr.Tarray.of_jv (Jv.new' (Jv.get Jv.global "Int32Array")
    [| Brr.Tarray.Buffer.to_jv (Brr.Tarray.buffer b); Jv.of_int (Brr.Tarray.byte_offset b); Jv.of_int n |])

external get : Brr.Tarray.int32 -> int -> int = "caml_js_get"
