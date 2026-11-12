(** What the page gives JavaScript (globalThis.texpresso_ocaml, see
    page.ml): functions and objects of the bindings, as values of their
    own. *)

type t
(** A value given to JavaScript. *)

val obj : (string * t) list -> t
(** An object of these fields. *)

val register : string -> t -> unit
(** [globalThis[name] = x] *)

val of_jv : Jv.t -> t
(** (for the bindings, and the sections not typed yet: their objects of
    JavaScript) *)

(* B2 group 6: an entry point *)

val async : (unit -> unit Fut.or_error) -> t
(** A function of JavaScript (its arguments ignored) that runs [f]: a
    promise of undefined, rejected with the error. *)
(* B2 group 1: the objects made for JavaScript, to the sections not typed
   yet *)

val to_jv : t -> Jv.t
(** (for app_main.ml, the console, until it is typed) *)
