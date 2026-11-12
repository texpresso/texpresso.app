(* The dialogs of the window (see window_dialogs.mli) *)

let alert text = ignore (Jv.call Jv.global "alert" [| Jv.of_jstr text |])
let confirm text = Jv.to_bool (Jv.call Jv.global "confirm" [| Jv.of_jstr text |])
let prompt message default =
  let r = Jv.call Jv.global "prompt" [| Jv.of_jstr message; Jv.of_jstr default |] in
  if Jv.is_none r then None else Some (Jv.to_jstr r)
