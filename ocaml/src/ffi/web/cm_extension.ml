(* (see cm_extension.mli) *)

type t = Jv.t

let empty = Jv.of_list Fun.id []

let view_plugin ?destroy ?api ~create ~update ~decorations () =
  let api = match api with Some a -> a | None -> Cm.get "ViewPlugin" in
  Cm.View_plugin.with_decorations ?destroy api ~create ~update ~decorations

let signal ty = Cm.Effect.of_ ty Jv.null
let to_jv x = x
