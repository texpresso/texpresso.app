(** The errors of JavaScript: those that its functions throw (the
    exception [Jv.Error] in OCaml), made and thrown as JavaScript does. *)

type t = Jv.Error.t
(** An Error (the error of {!Fut.or_error}). *)

val v : string -> t
(** [new Error(message)] *)

val message : t -> string

val of_exn : exn -> t option
(** The error of JavaScript that an exception is, or None. *)

val exn_message : exn -> string option
(** The message of the error of JavaScript that an exception is, or None. *)

val catch : (unit -> 'a) -> ('a, t) result
(** [f ()], or the error of JavaScript it threw (other exceptions go
    through). *)

val throw : name:string -> string -> 'a
(** Throw an error of this name ("TypeError", "RangeError"...) and
    message, as JavaScript would. *)
