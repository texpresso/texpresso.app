(** The errors of JavaScript (exceptions thrown, promises rejected), for
    the modules that only catch, make or read them: what Jv.Error is. *)

type t = Jv.Error.t
(** An error of JavaScript (also: any value thrown, as JavaScript allows). *)

exception Error of t
(** A JavaScript exception, as js_of_ocaml raises it (Jv.Error). *)

val v : string -> t
(** [new Error(message)] *)

val of_message : Jstr.t -> t
(** {!v} of a string of JavaScript. *)

val name : t -> Jstr.t
(** Its [name] (TypeError...). *)

val message : t -> Jstr.t
(** Its [message]. *)

val stack : t -> Jstr.t
(** Its [stack]. *)

val set_stack : t -> Jstr.t -> unit
(** [e.stack = s] *)

val of_exn : exn -> t
(** The error of a JavaScript exception, or one with the text of an OCaml
    exception. *)

val throw : string -> 'a
(** [throw new Error(message)] *)
