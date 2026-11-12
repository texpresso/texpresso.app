(* (see js_error.mli) *)

type t = Jv.Error.t
exception Error = Jv.Error

let v s = Jv.Error.v (Jstr.v s)
let of_message s = Jv.Error.v s
let name = Jv.Error.name
let message = Jv.Error.message
let stack = Jv.Error.stack
let set_stack e s = Jv.set (Jv.repr e) "stack" (Jv.of_jstr s)
let of_exn = function Jv.Error e -> e | e -> v (Printexc.to_string e)
let throw s = Jv.throw (Jstr.v s)
