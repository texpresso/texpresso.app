type target = Jv.t
let of_el = Brr.El.to_jv
let window = Jv.global

type event = Jv.t

let on ?(passive = false) ?(capture = false) target name f =
  let options = if passive || capture then Jv.obj [| "passive", Jv.of_bool passive; "capture", Jv.of_bool capture |]
    else Jv.false' in
  ignore (Jv.call target "addEventListener" [| Jv.of_string name; Jv.callback ~arity:1 (fun e -> f e; Jv.undefined); options |])

let prevent_default e = ignore (Jv.call e "preventDefault" [||])
let stop_propagation e = ignore (Jv.call e "stopPropagation" [||])
let default_prevented e = Jv.to_bool (Jv.get e "defaultPrevented")
let client e = Jv.to_float (Jv.get e "clientX"), Jv.to_float (Jv.get e "clientY")
let button e = Jv.to_int (Jv.get e "button")
let buttons e = Jv.to_int (Jv.get e "buttons")
let on_scrollbar el e =
  let r = Jv.call (Brr.El.to_jv el) "getBoundingClientRect" [||] and x, y = client e in
  let f o k = Jv.to_float (Jv.get o k) in
  let el = Brr.El.to_jv el in
  (* (overlay scroll bars take no room: a press on them is the element's
     own, not that of what it holds) *)
  Jv.strict_equal (Jv.get e "target") el
  || x -. f r "left" -. f el "clientLeft" >= f el "clientWidth" || y -. f r "top" -. f el "clientTop" >= f el "clientHeight"
let detail e = Jv.to_int (Jv.get e "detail")

type kind = Mouse | Pen | Touch
let kind e = match Jv.to_string (Jv.get e "pointerType") with "touch" -> Touch | "pen" -> Pen | _ -> Mouse

type pointer = Jv.t
let pointer e = Jv.get e "pointerId"
let same_pointer = Jv.strict_equal
let capture el p = ignore (Jv.call (Brr.El.to_jv el) "setPointerCapture" [| p |])

type modifiers = { shift : bool; ctrl : bool; alt : bool; meta : bool }
let modifiers e =
  let b k = Jv.to_bool (Jv.get e k) in
  { shift = b "shiftKey"; ctrl = b "ctrlKey"; alt = b "altKey"; meta = b "metaKey" }

let key e = Jv.to_string (Jv.get e "key")

let touches e =
  let t = Jv.get e "touches" in
  List.init (Jv.to_int (Jv.get t "length")) (fun i -> client (Jv.call t "item" [| Jv.of_int i |]))

let clipboard_text e = Jv.to_jstr (Jv.call (Jv.get e "clipboardData") "getData" [| Jv.of_string "text/plain" |])
let set_clipboard_text e text =
  ignore (Jv.call (Jv.get e "clipboardData") "setData" [| Jv.of_string "text/plain"; Jv.of_jstr text |])

type frame = Jv.t
let no_frame = Jv.of_int 0
let request_frame f = Jv.call Jv.global "requestAnimationFrame" [| Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined) |]
let cancel_frame id = ignore (Jv.call Jv.global "cancelAnimationFrame" [| id |])

type timer = Jv.t
let set_timeout ms f = Jv.call Jv.global "setTimeout" [| Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined); Jv.of_int ms |]
let clear_timeout t = ignore (Jv.call Jv.global "clearTimeout" [| t |])

let is_mac =
  let p = Jv.to_string (Jv.get (Jv.get Jv.global "navigator") "platform") in
  List.exists (fun s -> Option.is_some Jstr.(find_sub ~sub:(v s) (v p))) [ "Mac"; "iPhone"; "iPad" ]
let coarse_pointer () =
  Jv.to_bool (Jv.get (Jv.call Jv.global "matchMedia" [| Jv.of_string "(pointer: coarse)" |]) "matches")
let vibrate ms =
  let nav = Jv.get Jv.global "navigator" in
  if Jv.is_some (Jv.get nav "vibrate") then ignore (Jv.call nav "vibrate" [| Jv.of_int ms |])

let size el = let j = Brr.El.to_jv el in Jv.to_float (Jv.get j "offsetWidth"), Jv.to_float (Jv.get j "offsetHeight")

(* The documents a popup was placed in, with their listener of presses
   outside it *)
let documents = lazy (Jv.new' (Jv.get Jv.global "WeakSet") [||])
let outside : (Brr.El.t * (unit -> unit)) list ref = ref []

let watch doc =
  let docs = Lazy.force documents in
  if not (Jv.to_bool (Jv.call docs "has" [| doc |])) then begin
    ignore (Jv.call docs "add" [| doc |]);
    on ~capture:true doc "pointerdown" (fun e ->
        List.iter (fun (el, f) ->
            if not (Jv.to_bool (Jv.call (Brr.El.to_jv el) "contains" [| Jv.get e "target" |])) then f ())
          !outside)
  end

let on_press_outside el f =
  outside := (el, f) :: !outside;
  watch (Jv.get Jv.global "document")

let place_popup el e x y =
  let j = Brr.El.to_jv el in
  let doc = Jv.get (Jv.get e "target") "ownerDocument" in
  if not (Jv.strict_equal (Jv.get j "ownerDocument") doc) then ignore (Jv.call (Jv.get doc "body") "append" [| j |]);
  watch doc;
  let win = Jv.get doc "defaultView" in
  let w, h = size el in
  let iw = Jv.to_float (Jv.get win "innerWidth") and ih = Jv.to_float (Jv.get win "innerHeight") in
  let px f = Jv.of_string (Printf.sprintf "%gpx" f) in
  let style = Jv.get j "style" in
  Jv.set style "left" (px (Float.max 4. (Float.min x (iw -. w -. 4.))));
  Jv.set style "top" (px (Float.max 4. (if y +. h +. 4. > ih then y -. h else y)))

let focus ?(prevent_scroll = false) el =
  ignore (Jv.call (Brr.El.to_jv el) "focus" [| Jv.obj [| "preventScroll", Jv.of_bool prevent_scroll |] |])
let is_focused el =
  let j = Brr.El.to_jv el in
  Jv.strict_equal (Jv.get (Jv.get j "ownerDocument") "activeElement") j
