(* (see pending.mli) *)

type 'a t = { waiting : ('a -> unit) Js.Ints.t; mutable last : int }

let create () = { waiting = Js.Ints.create 8; last = 0 }
let last t = t.last

let resolve t id x =
  match Js.Ints.find_opt t.waiting id with
  | Some set -> Js.Ints.remove t.waiting id; set x
  | None -> ()

let add ?timeout t =
  t.last <- t.last + 1;
  let id = t.last in
  let fut, set = Fut.create () in
  Js.Ints.replace t.waiting id set;
  Option.iter (fun (ms, x) -> ignore (Brr.G.set_timeout ~ms (fun () -> resolve t id x))) timeout;
  id, fut

let ids t = List.sort Int.compare (Js.Ints.fold (fun id _ acc -> id :: acc) t.waiting [])

let settle_all t f = List.iter (fun id -> resolve t id (f id)) (ids t)
