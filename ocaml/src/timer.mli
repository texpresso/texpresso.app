(** A timer that runs one function at a time: set again, the one waiting
    is cancelled (debounces, delayed saves). *)

type t

val create : unit -> t

val after : t -> ms:int -> (unit -> unit) -> unit
(** f in ms milliseconds, instead of what was waiting *)

val after_f : t -> float -> (unit -> unit) -> unit
(** The same, in milliseconds as a float (whole ones are waited) *)

val cancel : t -> unit

val pending : t -> bool
(** Something is waiting (not while it runs) *)
