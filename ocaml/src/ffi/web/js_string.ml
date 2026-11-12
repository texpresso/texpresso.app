(* (see js_string.mli) *)

let string = lazy (Jv.get Jv.global "String")
let from_code_point n = Jv.to_jstr (Jv.call (Lazy.force string) "fromCodePoint" [| Jv.of_float n |])
let from_char_code n = Jv.to_jstr (Jv.call (Lazy.force string) "fromCharCode" [| Jv.of_float n |])
let replace_all s ~sub ~by = Jv.to_jstr (Jv.call (Jv.of_jstr s) "replaceAll" [| Jv.of_jstr sub; Jv.of_jstr by |])
let locale_compare (a : Jstr.t) (b : Jstr.t) = Jv.to_int (Jv.call (Jv.of_jstr a) "localeCompare" [| Jv.of_jstr b |])
let btoa (s : Jstr.t) = Jv.to_jstr (Jv.apply (Jv.get Jv.global "btoa") [| Jv.of_jstr s |])
