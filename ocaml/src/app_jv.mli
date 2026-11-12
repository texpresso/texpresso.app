(** The shared state of App (app.ml) as values of JavaScript, for the
    sections not typed yet: each opens it after App, these values in place
    of App's. (Wave B of the FFI extraction, B2, removes it as the sections
    are typed.) *)

val str : Jv.t -> Jstr.t
(** [String(x)], [`${x}`] *)

val decode : Jv.t -> Jstr.t
val editor : unit -> Jv.t
val states : Jv.t
val state_texts : Jv.t
val edited : Jv.t
val pending_put : Jv.t
val pending_remove : Jv.t
val editor_state : Jstr.t -> Jv.t
(** (undefined if none) *)

val editor_theme : Jv.t lazy_t
val editor_keys : Jv.t lazy_t
val editor_spell : Jv.t lazy_t
val log_shown : unit -> Jv.t
val diag_shown : unit -> Jv.t
val hash_params : unit -> Jv.t
val outputs : unit -> Jv.t
val kept : unit -> Jv.t
val worker_jv : unit -> Jv.t
(** The worker, or null *)

val state_of : Jstr.t -> Jv.t

val ask_engine : Jv.t -> Jv.t Fut.or_error
