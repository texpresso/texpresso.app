(** The errors of JavaScript, for the modules that handle them as OCaml
    values: an exception of JavaScript is [Jv.Error], which only the
    bindings may name. *)

type t = Jv.Error.t
(** An error of JavaScript (what was thrown: any value), the error of
    [Fut.or_error]. *)

val guard : (unit -> 'a Fut.or_error) -> 'a Fut.or_error
(** [f ()], an exception of JavaScript it raises as an error. *)

val catch : (unit -> 'a) -> ('a, t) result
(** [f ()], or the exception of JavaScript it raised. *)

val v : Jstr.t -> t
(** [new Error(message)] *)

val get : ('a, t) result -> 'a
(** The value, or the error raised as an exception of JavaScript (for a
    caller that catches them, as {!guard}). *)

val message : t -> Jstr.t
(** [String(e?.message ?? e)]: the message of an error, or what was thrown
    as text. *)

val name : t -> Jstr.t option
(** [e?.name], when a string ("NotFoundError"...). *)

val await : Jv.Promise.t -> Jv.t Fut.or_error
(** A future of a promise, a synchronous exception (not a promise) as an
    error. *)

val of_exn : exn -> t option
(** The error of JavaScript that an exception is, or None. *)

val exn_message : exn -> string option
(** The message of the error of JavaScript that an exception is, or None. *)

val throw : name:string -> string -> 'a
(** Throw an error of this name ("TypeError", "RangeError"...) and
    message, as JavaScript would. *)
