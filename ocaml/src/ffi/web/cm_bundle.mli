(** The bundle of vendor/codemirror, as index.html gives it (for {!Cm}). *)

val get : string -> Jv.t
(** An export of the bundle ("EditorView", "StateEffect"...): undefined
    before {!set} ran. *)

val set : Exports.t
(** The function of JavaScript that sets the bundle. *)
