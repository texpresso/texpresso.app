(* (see exports.mli) *)

type t = Jv.t

let obj fields = Jv.obj (Array.of_list fields)
let register name x = Jv.set Jv.global name x
let of_jv x = x
