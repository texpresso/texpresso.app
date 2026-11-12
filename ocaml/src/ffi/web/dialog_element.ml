(* The dialogs of the page (see dialog_element.mli) *)

let jv = Brr.El.to_jv
let show_modal d = ignore (Jv.call (jv d) "showModal" [||])
let close_with d v = ignore (Jv.call (jv d) "close" [| Jv.of_jstr v |])
let return_value d = Jv.to_jstr (Jv.get (jv d) "returnValue")
let set_return_value d v = Jv.set (jv d) "returnValue" (Jv.of_jstr v)

let element form name = Jv.get (Jv.get (jv form) "elements") name
let field form name = Brr.El.of_jv (element form name)
let value form name = Jv.to_jstr (Jv.get (element form name) "value")
let set_value form name v = Jv.set (element form name) "value" (Jv.of_jstr v)

let set_handler e typ f = Jv.set (jv e) ("on" ^ typ) (Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined))
