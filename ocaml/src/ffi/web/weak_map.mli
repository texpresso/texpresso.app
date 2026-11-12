(** WeakMap: values attached to objects of JavaScript (typed arrays...),
    by identity, kept as long as their object is. *)

type ('k, 'v) t

val create : unit -> ('k, 'v) t
(** [new WeakMap()]; the keys must be objects of JavaScript. *)

val find_opt : ('k, 'v) t -> 'k -> 'v option
(** [m.get(k)] (undefined: None). *)

val set : ('k, 'v) t -> 'k -> 'v -> unit
(** [m.set(k, v)] *)
