(* The exceptions of JavaScript *)

type t = Jv.Error.t

let v ?status message =
  let e = Jv.Error.v message in
  Option.iter (fun s -> Jv.set (Jv.of_error e) "status" (Jv.of_int s)) status;
  e

let throw ?name message = Jv.throw ?name message
let raise (e : t) : 'a = Stdlib.raise (Jv.Error e)
let catch f = try Ok (f ()) with Jv.Error e -> Error e

let message e =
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
