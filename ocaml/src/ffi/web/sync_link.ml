(* The link of a synced project *)

type t = Jv.t

let of_jv x = x
let value x = Idb.Value.of_jv x

let str x = if Js.Str.equal (Jv.typeof x) (Jstr.v "string") then Some (Jv.to_jstr x) else None
let prefer t = str (Jv.get t "prefer")

type entry = { hash : Jstr.t option; stamp : Jstr.t option }

let base t = Jv.get t "base"
let paths t = Jv.to_list Jv.to_jstr (Jv.call (Jv.get Jv.global "Object") "keys" [| base t |])

let find t path =
  let e = Jv.get' (base t) path in
  if Js.truthy e then Some { hash = str (Jv.get e "hash"); stamp = str (Jv.get e "stamp") } else None

let set t path ~hash ~stamp = Jv.set' (base t) path (Jv.obj [| "hash", Jv.of_jstr hash; "stamp", Jv.of_jstr stamp |])

let remove t path = ignore (Jv.call (Jv.get Jv.global "Reflect") "deleteProperty" [| base t; Jv.of_jstr path |])

(* B2 group 1: the link as Project.folder gives it *)
let of_value v = Idb.Value.to_jv v
