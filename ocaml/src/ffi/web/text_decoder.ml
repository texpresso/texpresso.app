(* (see text_decoder.mli) *)

let decode ?label bytes =
  let args = match label with Some l -> [| Jv.of_jstr l |] | None -> [||] in
  Jv.to_jstr (Jv.call (Jv.new' (Jv.get Jv.global "TextDecoder") args) "decode" [| Brr.Tarray.to_jv bytes |])

let latin1_decoder = lazy (Jv.new' (Jv.get Jv.global "TextDecoder") [| Jv.of_string "latin1" |])
let latin1 (data : Brr.Tarray.uint8) =
  Jv.to_jstr (Jv.call (Lazy.force latin1_decoder) "decode" [| Brr.Tarray.to_jv data |])
