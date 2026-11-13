(* (see timer.mli) *)

type t = { mutable id : Brr.G.timer_id option }

let create () = { id = None }
let cancel t = Option.iter Brr.G.stop_timer t.id; t.id <- None
let after t ~ms f = cancel t; t.id <- Some (Brr.G.set_timeout ~ms (fun () -> t.id <- None; f ()))
let after_f t ms f = after t ~ms:(int_of_float ms) f
let pending t = Option.is_some t.id
