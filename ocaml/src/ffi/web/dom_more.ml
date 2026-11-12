(* The DOM, more *)

let jv = Dom.jv
let show d = ignore (Jv.call (jv d) "show" [||])
let close d = ignore (Jv.call (jv d) "close" [||])
let is_open d = Js.truthy (Jv.get (jv d) "open")
let set_pointer_capture e id = ignore (Jv.call (jv e) "setPointerCapture" [| Jv.of_int id |])
let focusable e = not (Jv.is_none (Jv.get (jv e) "focus"))

module Media_query = struct
  type t = Jv.t
  let v q = Jv.call Jv.global "matchMedia" [| Jv.of_string q |]
  let matches m = Js.truthy (Jv.get m "matches")
  let on_change m f = ignore (Jv.call m "addEventListener" [| Jv.of_string "change"; Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined) |])
end
