type t = Brr.Window.t

let global : t = Brr.Window.of_jv Jv.global
let jv = Brr.Window.to_jv

let of_el el =
  let w = Jv.get (Jv.get (Brr.El.to_jv el) "ownerDocument") "defaultView" in
  if Jv.is_none w then global else Brr.Window.of_jv w

let device_pixel_ratio w = let d = Jv.get (jv w) "devicePixelRatio" in if Jv.is_none d then 1. else Jv.to_float d

type frame = Jv.t
let no_frame = Jv.of_int 0
let request_frame w f =
  Jv.call (jv w) "requestAnimationFrame" [| Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined) |]
let cancel_frame w id = ignore (Jv.call (jv w) "cancelAnimationFrame" [| id |])

let on_media_change_once w query f =
  let media = Jv.call (jv w) "matchMedia" [| Jv.of_string query |] in
  ignore (Jv.call media "addEventListener"
            [| Jv.of_string "change"; Jv.callback ~arity:1 (fun _ -> f ()); Jv.obj [| "once", Jv.true' |] |])
