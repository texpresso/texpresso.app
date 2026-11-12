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

let element_by_id ?also id =
  let e = Jv.call (Jv.get Jv.global "document") "getElementById" [| Jv.of_string id |] in
  Brr.El.of_jv (match also with
      | Some d when Jv.is_null e -> Jv.call (Brr.Document.to_jv d) "getElementById" [| Jv.of_string id |]
      | _ -> e)

let location_hash () = Jv.to_jstr (Jv.get (Jv.get Jv.global "location") "hash")

let session_set key value =
  try ignore (Jv.call (Jv.get Jv.global "sessionStorage") "setItem" [| Jv.of_string key; Jv.of_jstr value |])
  with Jv.Error _ -> ()

let performance_now () = Jv.to_float (Jv.call (Jv.get Jv.global "performance") "now" [||])
let reload () = ignore (Jv.call (Jv.get Jv.global "location") "reload" [||])

(* B2 group 3: the editor *)

let show_modal d = ignore (Jv.call (jv d) "showModal" [||])
let contains e node =
  Jv.to_bool (Jv.call (jv e) "contains" [| match node with Some n -> Brr.Ev.target_to_jv n | None -> Jv.null |])
let platform () = Jv.to_jstr (Jv.get (Jv.get Jv.global "navigator") "platform")
