(** An extension of CodeMirror (a plugin, a keymap, a list of them...),
    as the editor's states take it. A value of JavaScript, as the views of
    cm.mli still are. *)

type t = Jv.t

val empty : t
(** [[]], no extension. *)
