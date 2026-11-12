(* Numbers as JavaScript writes them *)

let to_fixed x digits = Jv.to_jstr (Jv.call (Jv.of_float x) "toFixed" [| Jv.of_int digits |])
let to_string ~radix x = Jv.to_jstr (Jv.call (Jv.of_float x) "toString" [| Jv.of_int radix |])
let parse_float s = Jv.to_float (Jv.apply (Jv.get Jv.global "parseFloat") [| Jv.of_jstr s |])
let random () = Jv.to_float (Jv.call (Jv.get Jv.global "Math") "random" [||])
