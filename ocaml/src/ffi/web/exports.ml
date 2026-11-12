(* (see exports.mli) *)

type t = Jv.t

let obj fields = Jv.obj (Array.of_list fields)
let register name x = Jv.set Jv.global name x
let of_jv x = x

(* B2 group 1: the objects made for JavaScript, to the sections not typed
   yet (app_main.ml) *)
let to_jv x = x
