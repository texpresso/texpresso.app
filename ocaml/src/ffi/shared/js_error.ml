type t = Jv.Error.t

let v message = Jv.Error.v (Jstr.v message)
let message e = Jstr.to_string (Jv.Error.message e)
let of_exn = function Jv.Error e -> Some e | _ -> None
let exn_message = function Jv.Error e -> Some (message e) | _ -> None
let catch f = match f () with x -> Ok x | exception Jv.Error e -> Error e
let throw ~name message = Jv.throw ~name:(Jstr.v name) (Jstr.v message)
