let parse_float s = Jv.to_float (Jv.apply (Jv.get Jv.global "parseFloat") [| Jv.of_jstr s |])

module Words = struct
  type t = Jv.t

  let of_bytes b n =
    Jv.new' (Jv.get Jv.global "Int32Array")
      [| Brr.Tarray.Buffer.to_jv (Brr.Tarray.buffer b); Jv.of_int (Brr.Tarray.byte_offset b); Jv.of_int n |]

  external get : t -> int -> int = "caml_js_get"
end

module Value = struct
  let is_number v = Js.Str.equal (Jv.typeof v) (Jstr.v "number")
  let to_number v = Jv.to_float (Jv.apply (Jv.get Jv.global "Number") [| v |])
  let to_jstr v = Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| v |])
  let of_float = Jv.of_float
  let of_jstr = Jv.of_jstr
end

external set_byte : Brr.Tarray.uint8 -> int -> int -> unit = "caml_js_set"
