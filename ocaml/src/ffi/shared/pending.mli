(** Requests waiting for their answers, by id (those of a worker): the
    future of each, resolved once (a late or unknown answer: ignored). *)

type 'a t

val create : unit -> 'a t

val add : ?timeout:int * 'a -> 'a t -> int * 'a Fut.t
(** A new request: its id (1, 2, ... in order) and the future of its
    answer; [timeout (ms, value)]: value if none came by then *)

val last : 'a t -> int
(** The id given last (0 before any) *)

val resolve : 'a t -> int -> 'a -> unit
(** The answer of a request (nothing if it is not waiting) *)

val ids : 'a t -> int list
(** Those waiting, in order *)

val settle_all : 'a t -> (int -> 'a) -> unit
(** All those waiting answered, by id (a worker gone) *)
