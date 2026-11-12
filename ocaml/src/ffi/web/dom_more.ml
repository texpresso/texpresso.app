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

(* B2 groups 4 and 6: dialogs, forms, sharing *)
let confirm text = Jv.to_bool (Jv.call Jv.global "confirm" [| Jv.of_jstr text |])
let show_modal d = ignore (Jv.call (jv d) "showModal" [||])
let close_with d value = ignore (Jv.call (jv d) "close" [| Jv.of_jstr value |])
let return_value d = Jv.to_jstr (Jv.get (jv d) "returnValue")
let set_return_value d value = Jv.set (jv d) "returnValue" (Jv.of_jstr value)
let submitter e = let s = Jv.get (Brr.Ev.to_jv e) "submitter" in if Jv.is_none s then None else Some (Brr.El.of_jv s)
let request_submit form = ignore (Jv.call (jv form) "requestSubmit" [||])
let form_element form name = Brr.El.of_jv (Jv.get (Jv.get (jv form) "elements") name)
let contains a b = Jv.to_bool (Jv.call (jv a) "contains" [| jv b |])
let client_rects e =
  Jv.to_list (fun r -> let f k = Jv.to_float (Jv.get r k) in
               { Dom.left = f "left"; top = f "top"; right = f "right"; bottom = f "bottom"; width = f "width"; height = f "height" })
    (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.call (jv e) "getClientRects" [||] |])
let style_property e name = Jv.to_jstr (Jv.call (Jv.get (jv e) "style") "getPropertyValue" [| Jv.of_jstr name |])
let exec_copy () = ignore (Jv.call (Jv.get Jv.global "document") "execCommand" [| Jv.of_string "copy" |])
let navigator () = Jv.get Jv.global "navigator"
let can_share () = not (Jv.is_none (Jv.get (navigator ()) "share"))
let share ~title ~text ~url =
  let data = Jv.obj [| "title", Jv.of_jstr title; "text", Jv.of_jstr text; "url", Jv.of_jstr url |] in
  ignore (Jv.call (Jv.call (navigator ()) "share" [| data |]) "catch" [| Jv.callback ~arity:1 (fun _ -> Jv.undefined) |])
let set_handler e type' f = Jv.set (jv e) ("on" ^ type') (Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined))
let on_attributes e names f =
  let observer = Jv.new' (Jv.get Jv.global "MutationObserver") [| Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined) |] in
  ignore (Jv.call observer "observe" [| jv e; Jv.obj [| "attributes", Jv.true'; "attributeFilter", Jv.of_list Jv.of_string names |] |])

let form_value form name = Jv.to_jstr (Jv.get (Jv.get (Jv.get (jv form) "elements") name) "value")
let set_form_value form name value = Jv.set (Jv.get (Jv.get (jv form) "elements") name) "value" (Jv.of_jstr value)
let alert text = ignore (Jv.call Jv.global "alert" [| Jv.of_jstr text |])
let prompt message default =
  let r = Jv.call Jv.global "prompt" [| Jv.of_jstr message; Jv.of_jstr default |] in
  if Jv.is_none r then None else Some (Jv.to_jstr r)

(* B2 group 3: the editor *)

let contains_target e node =
  Jv.to_bool (Jv.call (jv e) "contains" [| match node with Some n -> Brr.Ev.target_to_jv n | None -> Jv.null |])
let platform () = Jv.to_jstr (Jv.get (Jv.get Jv.global "navigator") "platform")
let css_escape s = Jv.to_jstr (Jv.call (Jv.get Jv.global "CSS") "escape" [| Jv.of_jstr s |])

(* B2 group 2: the state of the page, for a crash report *)

let service_worker_controlled () =
  let sw = Jv.get (Jv.get Jv.global "navigator") "serviceWorker" in
  not (Jv.is_none sw) && Js.truthy (Jv.get sw "controller")

