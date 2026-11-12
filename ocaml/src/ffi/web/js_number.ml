(* Numbers as JavaScript writes them *)

let to_fixed x digits = Jv.to_jstr (Jv.call (Jv.of_float x) "toFixed" [| Jv.of_int digits |])
