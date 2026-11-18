type t = Jv.t

let none = Jv.null
let list v = if Jv.is_none v then [] else Jv.to_list Fun.id v
let target e = Brr.El.of_jv (Jv.get e "target")

let intersection w ~root ~root_margin f =
  Jv.new' (Jv.get (Brr.Window.to_jv w) "IntersectionObserver") [|
    Jv.callback ~arity:1 (fun entries ->
        f (List.map (fun e -> target e, Js.truthy (Jv.get e "isIntersecting")) (list entries)));
    Jv.obj [| "root", Brr.El.to_jv root; "rootMargin", Jv.of_string root_margin |] |]

let resize w f =
  Jv.new' (Jv.get (Brr.Window.to_jv w) "ResizeObserver") [|
    Jv.callback ~arity:1 (fun entries ->
        f (List.map (fun e ->
            let boxes = Jv.get e "devicePixelContentBoxSize" in
            let box = if Jv.is_none boxes then Jv.undefined else Jv.Jarray.get boxes 0 in
            target e,
            if Jv.is_none box then None
            else Some (Jv.to_float (Jv.get box "inlineSize"), Jv.to_float (Jv.get box "blockSize")))
            (list entries))) |]

let observe o el = ignore (Jv.call o "observe" [| Brr.El.to_jv el |])
(* (WebKit has no such box: a TypeError. An observer of the preview's
   window, detached, throws that of its window, not an instance of this
   one's Error: js_of_ocaml makes it a Failure, not a Jv.Error) *)
let observe_device_pixels o el =
  try ignore (Jv.call o "observe" [| Brr.El.to_jv el; Jv.obj [| "box", Jv.of_string "device-pixel-content-box" |] |])
  with Jv.Error _ | Failure _ -> ()
let unobserve o el = ignore (Jv.call o "unobserve" [| Brr.El.to_jv el |])
let disconnect o = if not (Jv.is_none o) then ignore (Jv.call o "disconnect" [||])
