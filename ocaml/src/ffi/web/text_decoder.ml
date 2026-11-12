(* (see text_decoder.mli) *)

let decode ?label bytes =
  let args = match label with Some l -> [| Jv.of_jstr l |] | None -> [||] in
  Jv.to_jstr (Jv.call (Jv.new' (Jv.get Jv.global "TextDecoder") args) "decode" [| Brr.Tarray.to_jv bytes |])
