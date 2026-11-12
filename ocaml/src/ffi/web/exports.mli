(** What the page gives JavaScript (globalThis.texpresso_ocaml, see
    page.ml): functions and objects of the bindings, as values of their
    own. *)

type t
(** A value given to JavaScript. *)

val obj : (string * t) list -> t
(** An object of these fields. *)

val register : string -> t -> unit
(** [globalThis[name] = x] *)

val async : (unit -> unit Fut.or_error) -> t
(** A function of JavaScript (its arguments ignored) that runs [f]: a
    promise of undefined, rejected with the error. *)

(** {1 For the bindings} *)

val of_jv : Jv.t -> t
(** An object of JavaScript a binding made *)

val to_jv : t -> Jv.t
(** (Console_api: the objects of Project_api in window.texpresso) *)
