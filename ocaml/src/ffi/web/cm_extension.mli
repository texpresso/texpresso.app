(** Extensions of the editor (CodeMirror) as a type of their own, for the
    modules that make them (authors.ml); what else they need of CodeMirror
    beyond cm.ml. *)

type t
(** An extension of the editor. *)

val view_plugin :
  ?destroy:('a -> unit) -> create:(Cm.View.t -> 'a) -> update:('a -> Cm.Update.t -> unit) ->
  decorations:('a -> Cm.Decoration.set) -> unit -> t
(** {!Cm.View_plugin.with_decorations}, with the ViewPlugin of the bundle. *)

val signal : Cm.Effect.type_ -> Cm.Effect.t
(** An effect of the type, of no value (null). *)

val to_jv : t -> Jv.t
