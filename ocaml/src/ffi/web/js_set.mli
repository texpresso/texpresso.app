(** Sets of JavaScript of strings, that keep the order in which their
    elements came, and that a page may read as they are (the console). *)

type t

val create : unit -> t
(** [new Set()] *)

val mem : t -> Jstr.t -> bool
val add : t -> Jstr.t -> unit
val remove : t -> Jstr.t -> unit
val clear : t -> unit
val length : t -> int

val elements : t -> Jstr.t list
(** In the order they came. *)

val to_jv : t -> Jv.t
(** The Set (for the sections not typed yet). *)
