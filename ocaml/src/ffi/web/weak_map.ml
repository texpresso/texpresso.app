(* WeakMap *)

type ('k, 'v) t = Jv.t

let create () = Jv.new' (Jv.get Jv.global "WeakMap") [||]
let find_opt m k =
  let v = Jv.call m "get" [| Jv.repr k |] in
  if Jv.is_undefined v then None else Some (Obj.magic v)
let replace m k v = ignore (Jv.call m "set" [| Jv.repr k; Jv.repr v |])
