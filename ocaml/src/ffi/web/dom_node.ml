(* What Brr does not say of the nodes (see dom_node.mli) *)

let contains e target =
  Jv.to_bool (Jv.call (Brr.El.to_jv e) "contains" [| match target with Some t -> Brr.Ev.target_to_jv t | None -> Jv.null |])
let css_escape s = Jv.to_jstr (Jv.call (Jv.get Jv.global "CSS") "escape" [| Jv.of_jstr s |])
