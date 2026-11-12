(* (see dom_views.mli) *)

let window_document w = Brr.Document.of_jv (Jv.get (Brr.Window.to_jv w) "document")
let focus_window w = ignore (Jv.call (Brr.Window.to_jv w) "focus" [||])
let scroll_to x y = ignore (Jv.call Jv.global "scrollTo" [| Jv.of_float x; Jv.of_float y |])

let clone el = Brr.El.of_jv (Jv.call (Brr.El.to_jv el) "cloneNode" [| Jv.true' |])
let contains el other = Jv.to_bool (Jv.call (Brr.El.to_jv el) "contains" [| Brr.El.to_jv other |])

type place = { parent : Jv.t; next : Jv.t }
let place el = let e = Brr.El.to_jv el in { parent = Jv.get e "parentNode"; next = Jv.get e "nextSibling" }
let put_back p el = ignore (Jv.call p.parent "insertBefore" [| Brr.El.to_jv el; p.next |])

let scroll_into_view ~block el =
  ignore (Jv.call (Brr.El.to_jv el) "scrollIntoView" [| Jv.obj [| "block", Jv.of_string block |] |])

type observer = Jv.t
let no_observer = Jv.null
let observe_attributes el f =
  let o = Jv.new' (Jv.get Jv.global "MutationObserver") [| Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined) |] in
  ignore (Jv.call o "observe" [| Brr.El.to_jv el; Jv.obj [| "attributes", Jv.true' |] |]);
  o
let disconnect o = if not (Jv.is_none o) then ignore (Jv.call o "disconnect" [||])

let redispatch_key e doc =
  let e = Brr.Ev.to_jv e in
  let copy = Jv.new' (Jv.get Jv.global "KeyboardEvent")
      [| Jv.of_string "keydown";
         Jv.obj (Array.map (fun k -> k, Jv.get e k)
                   [| "key"; "code"; "ctrlKey"; "shiftKey"; "altKey"; "metaKey"; "repeat" |]);
      |] in
  Jv.set copy "bubbles" Jv.true';
  ignore (Jv.call (Brr.Document.to_jv doc) "dispatchEvent" [| copy |]);
  Js.truthy (Jv.get copy "defaultPrevented")

let request_fullscreen el f =
  let el = Brr.El.to_jv el in
  if not (Jv.is_none (Jv.get el "requestFullscreen")) then
    ignore (Jv.call (Jv.call el "requestFullscreen" [||]) "then"
              [| Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined); Jv.callback ~arity:1 (fun _ -> Jv.undefined) |])

type object_url = Jv.t
let no_object_url = Jv.null
let object_url bytes ~type_ =
  Jv.call (Jv.get Jv.global "URL") "createObjectURL"
    [| Jv.new' (Jv.get Jv.global "Blob") [| Jv.of_list Brr.Tarray.to_jv [ bytes ]; Jv.obj [| "type", Jv.of_string type_ |] |] |]
let revoke_object_url u =
  if Js.truthy u then ignore (Jv.call (Jv.get Jv.global "URL") "revokeObjectURL" [| u |])
let url u = Jv.to_jstr u

let persist_storage () =
  let storage = Jv.get (Jv.get Jv.global "navigator") "storage" in
  if not (Jv.is_none storage) && not (Jv.is_none (Jv.get storage "persist")) then ignore (Jv.call storage "persist" [||])
