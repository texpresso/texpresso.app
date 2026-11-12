(* The errors of JavaScript *)

type t = Jv.Error.t

let guard f = try f () with Jv.Error e -> Fut.return (Error e)
let catch f = try Ok (f ()) with Jv.Error e -> Error e
let v m = Jv.Error.v m
let get = function Ok x -> x | Error e -> raise (Jv.Error e)

let message (e : Jv.Error.t) =
  let e = Jv.repr e in
  let m = if Jv.is_none e then Jv.undefined else Jv.get e "message" in
  Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| (if Jv.is_none m then e else m) |])

let name (e : Jv.Error.t) =
  let e = Jv.repr e in
  if Jv.is_none e then None
  else let n = Jv.get e "name" in if Js.Str.equal (Jv.typeof n) (Jstr.v "string") then Some (Jv.to_jstr n) else None

let await p = try Js.await_js p with Jv.Error e -> Fut.return (Error e)

let of_exn = function Jv.Error e -> Some e | _ -> None
let exn_message = function Jv.Error e -> Some (Jstr.to_string (Jv.Error.message e)) | _ -> None
let throw ~name message = Jv.throw ~name:(Jstr.v name) (Jstr.v message)
