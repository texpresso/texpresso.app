(** The values of CodeMirror ({!Cm}) as values of JavaScript, and back:
    for the sections not typed yet (wave B of the FFI extraction, B2,
    removes this module). The conversions are the identity. *)

val get : string -> Jv.t
(** An export of the bundle ("EditorView", "keymap"...). *)

external view : Cm.View.t -> Jv.t = "%identity"
external to_view : Jv.t -> Cm.View.t = "%identity"

external state : Cm.State.t -> Jv.t = "%identity"
external to_state : Jv.t -> Cm.State.t = "%identity"

external text : Cm.Text.t -> Jv.t = "%identity"
external to_text : Jv.t -> Cm.Text.t = "%identity"

external changes : Cm.Changes.t -> Jv.t = "%identity"
external to_changes : Jv.t -> Cm.Changes.t = "%identity"

external transaction : Cm.Transaction.t -> Jv.t = "%identity"
external to_transaction : Jv.t -> Cm.Transaction.t = "%identity"

external update : Cm.Update.t -> Jv.t = "%identity"
external to_update : Jv.t -> Cm.Update.t = "%identity"

external effect_ : Cm.Effect.t -> Jv.t = "%identity"
external to_effect : Jv.t -> Cm.Effect.t = "%identity"

external effect_type : Cm.Effect.type_ -> Jv.t = "%identity"
external to_effect_type : Jv.t -> Cm.Effect.type_ = "%identity"

external extension : Cm.Extension.t -> Jv.t = "%identity"
external to_extension : Jv.t -> Cm.Extension.t = "%identity"

external compartment : Cm.Compartment.t -> Jv.t = "%identity"
external to_compartment : Jv.t -> Cm.Compartment.t = "%identity"

external selection : Cm.Selection.t -> Jv.t = "%identity"
external to_selection : Jv.t -> Cm.Selection.t = "%identity"

external range : Cm.Selection.range -> Jv.t = "%identity"
external to_range : Jv.t -> Cm.Selection.range = "%identity"

external decoration : Cm.Decoration.t -> Jv.t = "%identity"
external to_decoration : Jv.t -> Cm.Decoration.t = "%identity"

external decoration_set : Cm.Decoration.set -> Jv.t = "%identity"
external to_decoration_set : Jv.t -> Cm.Decoration.set = "%identity"

external decoration_api : Cm.Decoration.api -> Jv.t = "%identity"
external to_decoration_api : Jv.t -> Cm.Decoration.api = "%identity"

external view_plugin_api : Cm.View_plugin.api -> Jv.t = "%identity"
external to_view_plugin_api : Jv.t -> Cm.View_plugin.api = "%identity"

external widget : Cm.Widget.t -> Jv.t = "%identity"
external to_widget : Jv.t -> Cm.Widget.t = "%identity"
