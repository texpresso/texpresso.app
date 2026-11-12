(** The exceptions of JavaScript, as the app makes, throws, catches and
    reads them: Error objects, and any value thrown (an AbortError of a
    signal, a TypeError of the browser...). They are the errors of
    [Fut.or_error]. *)

type t = Jv.Error.t

val v : ?status:int -> Jstr.t -> t
(** [new Error(message)], with a property status if given (the status of
    an HTTP answer). *)

val throw : ?name:Jstr.t -> Jstr.t -> 'a
(** Throws a new Error (of that name: TypeError...). *)

val raise : t -> 'a
(** Throws it again. *)

val catch : (unit -> 'a) -> ('a, t) result
(** [f ()], or what it threw. *)

val message : t -> Jstr.t
(** [e.message || String(e)]: the message of any value thrown. *)

val message_opt : t -> Jstr.t option
(** [e?.message], None when null or undefined, else as text. *)

val is_abort : t -> bool
(** [e.name === 'AbortError']: an abort (of a signal, of fetch). *)

val status : t -> int option
(** [e.status], when an integer (see {!v}). *)

val throw_if_aborted : Brr.Abort.Signal.t -> unit
(** [signal.throwIfAborted()]: throws its reason (an AbortError) once
    aborted. *)
