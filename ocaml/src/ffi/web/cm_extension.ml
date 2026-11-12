(* (see cm_extension.mli) *)

type t = Jv.t

let view_plugin ?destroy ~create ~update ~decorations () =
  Cm.View_plugin.with_decorations ?destroy (Cm.get "ViewPlugin") ~create ~update ~decorations

let signal ty = Cm.Effect.of_ ty Jv.null
let to_jv x = x
