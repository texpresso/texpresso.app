(** WeakMap: values attached to objects of JavaScript (typed arrays...),
    as long as they live. *)

type ('k, 'v) t

val create : unit -> ('k, 'v) t
(** [new WeakMap()]; its keys are objects of JavaScript (not ints). *)

val find_opt : ('k, 'v) t -> 'k -> 'v option
val replace : ('k, 'v) t -> 'k -> 'v -> unit
