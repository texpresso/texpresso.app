(** The uncaught errors and rejections of the page (the events "error" and
    "unhandledrejection" of the window), as texts. *)

type error = {
  message : Jstr.t;  (** [String(e.message ?? '')] *)
  filename : Jstr.t option;  (** the script, when said (a string) *)
  place : Jstr.t;  (** "filename:lineno:colno" *)
  error_message : Jstr.t option;  (** [String(e.error.message)], if any *)
  error_stack : Jstr.t option;  (** [String(e.error.stack)], if any *)
}

type rejection = {
  reason : Jstr.t;  (** [String(reason.message ?? reason ?? '')] *)
  stack : Jstr.t;  (** [String(reason.stack)], or "" *)
}

val on_error : (error -> unit) -> unit
(** [f e] at each uncaught error, for good. *)

val on_rejection : (rejection -> unit) -> unit
(** [f r] at each promise rejected and not handled, for good. *)
