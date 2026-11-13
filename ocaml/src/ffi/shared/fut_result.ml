(* (see fut_result.mli) *)

let guard = Js_error.guard
let ( let* ) f k = Fut.bind f (function Ok x -> guard (fun () -> k x) | Error e -> Fut.return (Error e))
let ok x = Fut.return (Ok x)
