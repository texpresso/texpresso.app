(* The errors of JavaScript *)

type t = Jv.Error.t

let guard f = try f () with Jv.Error e -> Fut.return (Error e)
let catch f = try Ok (f ()) with Jv.Error e -> Error e
let v ?status m =
  let e = Jv.Error.v m in
  Option.iter (fun s -> Jv.set (Jv.of_error e) "status" (Jv.of_int s)) status;
  e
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
let throw ?name message = Jv.throw ?name message
let raise (e : t) : 'a = Stdlib.raise (Jv.Error e)

let describe e =
  let e = Jv.repr e in
  let m = if Jv.is_none e then Jv.undefined else Jv.get e "message" in
  if Js.truthy m then Jv.to_jstr m else Jv.to_jstr (Jv.call Jv.global "String" [| e |])

let message_opt e =
  let e = Jv.repr e in
  let m = if Jv.is_none e then Jv.undefined else Jv.get e "message" in
  if Jv.is_none m then None else Some (Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| m |]))

let is_abort e = Jv.strict_equal (Jv.get (Jv.repr e) "name") (Jv.of_string "AbortError")

let status e =
  let s = Jv.get (Jv.repr e) "status" in
  if Js.Str.equal (Jv.typeof s) (Jstr.v "number") && Float.is_integer (Jv.to_float s) then Some (Jv.to_int s)
  else None

let throw_if_aborted s = ignore (Jv.call (Brr.Abort.Signal.to_jv s) "throwIfAborted" [||])
let of_any = function Jv.Error e -> e | e -> Jv.Error.v (Jstr.v (Printexc.to_string e))
let stack = Jv.Error.stack
let set_stack e s = Jv.set (Jv.repr e) "stack" (Jv.of_jstr s)

(* (last: Error is the constructor of result above) *)
exception Error = Jv.Error
