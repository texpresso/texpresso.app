(** Extensions of the editor (CodeMirror) as a type of their own, for the
    modules that make them (authors.ml); what else they need of CodeMirror
    beyond cm.ml. *)

type t
(** An extension of the editor (a plugin, a keymap, a list of them...). *)

val empty : t
(** [[]], no extension. *)

val view_plugin :
  ?destroy:('a -> unit) -> ?api:Cm.View_plugin.api -> create:(Cm.View.t -> 'a) -> update:('a -> Cm.Update.t -> unit) ->
  decorations:('a -> Cm.Decoration.set) -> unit -> t
(** {!Cm.View_plugin.with_decorations}, with this ViewPlugin (default: that
    of the bundle). *)

val signal : Cm.Effect.type_ -> Cm.Effect.t
(** An effect of the type, of no value (null). *)

val to_jv : t -> Jv.t
