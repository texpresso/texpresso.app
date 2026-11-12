(** The errors of JavaScript, for the modules that handle them as OCaml
    values: an exception of JavaScript is [Jv.Error], which only the
    bindings may name. *)

type t = Jv.Error.t
(** An error of JavaScript (what was thrown: any value), the error of
    [Fut.or_error]. *)

exception Error of t
(** A JavaScript exception, as js_of_ocaml raises it (Jv.Error). *)

val guard : (unit -> 'a Fut.or_error) -> 'a Fut.or_error
(** [f ()], an exception of JavaScript it raises as an error. *)

val catch : (unit -> 'a) -> ('a, t) result
(** [f ()], or the exception of JavaScript it raised. *)

val v : ?status:int -> Jstr.t -> t
(** [new Error(message)], with a property status if given (the status of
    an HTTP answer). *)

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

val throw : ?name:Jstr.t -> Jstr.t -> 'a
(** Throws a new Error (of that name: TypeError, RangeError...), as
    JavaScript would. *)

val raise : t -> 'a
(** Throws it again. *)

val describe : t -> Jstr.t
(** [e.message || String(e)]: the message of any value thrown (an empty
    message: the error as text, unlike {!message}). *)

val message_opt : t -> Jstr.t option
(** [e?.message], None when null or undefined, else as text. *)

val is_abort : t -> bool
(** [e.name === 'AbortError']: an abort (of a signal, of fetch). *)

val status : t -> int option
(** [e.status], when an integer (see {!v}). *)

val throw_if_aborted : Brr.Abort.Signal.t -> unit
(** [signal.throwIfAborted()]: throws its reason (an AbortError) once
    aborted. *)

val of_any : exn -> t
(** The error of a JavaScript exception, or an Error with the text of an
    OCaml exception. *)

val stack : t -> Jstr.t
(** Its [stack]. *)

val set_stack : t -> Jstr.t -> unit
(** [e.stack = s] *)
