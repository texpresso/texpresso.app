(* fzstd (vendor/fzstd.mjs) *)

type t = Jv.t

let load () : t Fut.or_error = Fut.of_promise ~ok:Fun.id (Js.import "vendor/fzstd.mjs")
let decompress m bytes = Brr.Tarray.of_jv (Jv.call m "decompress" [| Brr.Tarray.to_jv bytes |])
