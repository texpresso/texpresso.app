(** Futures of results (Fut.or_error): what most modules chain them with. *)

val guard : (unit -> 'a Fut.or_error) -> 'a Fut.or_error
(** [f ()], an exception of JavaScript it raises as an error
    ({!Js_error.guard}). *)

val ( let* ) : 'a Fut.or_error -> ('a -> 'b Fut.or_error) -> 'b Fut.or_error
(** The binding of futures of results, the continuation {!guard}ed. *)

val ok : 'a -> ('a, 'b) result Fut.t
(** [Fut.return (Ok x)] *)
