(** Maps of JavaScript keyed by strings, that keep the order in which their
    keys came, and that a page may read as they are (for the tests and the
    console): those whose values are values of JavaScript (Uint8Arrays...).
    (Js.Tbl: the same, for any value of OCaml.) *)

type 'a t

val create : unit -> 'a t
(** [new Map()] *)

val find_opt : 'a t -> Jstr.t -> 'a option
val mem : 'a t -> Jstr.t -> bool
val replace : 'a t -> Jstr.t -> 'a -> unit
(** [m.set(k, v)] (a new key last) *)

val remove : 'a t -> Jstr.t -> bool
(** [m.delete(k)]: whether there was a value. *)

val clear : 'a t -> unit
val length : 'a t -> int

val keys : 'a t -> Jstr.t list
(** In the order they came. *)

val bindings : 'a t -> (Jstr.t * 'a) list
(** In the order they came. *)

val to_jv : 'a t -> Jv.t
(** The Map. *)
