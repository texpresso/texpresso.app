(* (see js_set.mli) *)

type t = Jv.t

let create () = Jv.new' (Jv.get Jv.global "Set") [||]
let mem s x = Jv.to_bool (Jv.call s "has" [| Jv.of_jstr x |])
let add s x = ignore (Jv.call s "add" [| Jv.of_jstr x |])
let remove s x = ignore (Jv.call s "delete" [| Jv.of_jstr x |])
let clear s = ignore (Jv.call s "clear" [||])
let length s = Jv.to_int (Jv.get s "size")
let elements s = Jv.to_list Jv.to_jstr (Jv.call (Jv.get Jv.global "Array") "from" [| s |])
let to_jv s = s
