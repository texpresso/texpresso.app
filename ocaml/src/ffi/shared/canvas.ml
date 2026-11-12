type canvas = Brr_canvas.Canvas.t
type ctx = Jv.t
type path = Jv.t
type gradient = Jv.t
type pattern = Jv.t
type style = Jv.t
type image = Jv.t

let call o m args = ignore (Jv.call o m args)
let f = Jv.of_float
let jv = Brr_canvas.Canvas.to_jv

(* Canvases *)
let create_canvas () =
  Brr_canvas.Canvas.of_jv (Jv.call (Jv.get Jv.global "document") "createElement" [| Jv.of_string "canvas" |])
let width c = Jv.to_float (Jv.get (jv c) "width")
let height c = Jv.to_float (Jv.get (jv c) "height")
let set_width c w = Jv.set (jv c) "width" (f w)
let set_height c h = Jv.set (jv c) "height" (f h)
let context c : ctx = Jv.call (jv c) "getContext" [| Jv.of_string "2d" |]
let ctx_canvas c = Brr_canvas.Canvas.of_jv (Jv.get c "canvas")

(* Path2D *)
let path () : path = Jv.new' (Jv.get Jv.global "Path2D") [||]
let path_move_to p x y = call p "moveTo" [| f x; f y |]
let path_line_to p x y = call p "lineTo" [| f x; f y |]
let path_bezier_curve_to p x1 y1 x2 y2 x y = call p "bezierCurveTo" [| f x1; f y1; f x2; f y2; f x; f y |]
let path_quadratic_curve_to p x1 y1 x y = call p "quadraticCurveTo" [| f x1; f y1; f x; f y |]
let path_close p = call p "closePath" [||]

(* The context *)
let save c = call c "save" [||]
let restore c = call c "restore" [||]
let begin_path c = call c "beginPath" [||]
let close_path c = call c "closePath" [||]
let move_to c x y = call c "moveTo" [| f x; f y |]
let line_to c x y = call c "lineTo" [| f x; f y |]
let rect c x y w h = call c "rect" [| f x; f y; f w; f h |]
let arc c x y r a0 a1 = call c "arc" [| f x; f y; f r; f a0; f a1 |]
let fill ?path ?rule c =
  let rule = Option.map Jv.of_string rule in
  call c "fill" (Array.of_list (List.filter_map Fun.id [path; rule]))
let stroke ?path c = call c "stroke" (match path with Some p -> [| p |] | None -> [||])
let clip ?path ?rule c =
  let rule = Option.map Jv.of_string rule in
  call c "clip" (Array.of_list (List.filter_map Fun.id [path; rule]))
let fill_rect c x y w h = call c "fillRect" [| f x; f y; f w; f h |]
external set_transform : ctx -> float -> float -> float -> float -> float -> float -> unit
  = "texpresso_ctx_set_transform"
(* The transform of a matrix [| a; b; c; d; e; f |] *)
external transform : ctx -> float array -> unit = "texpresso_ctx_transform"
(* The path filled with the non-zero rule *)
external fill_path : ctx -> path -> unit = "texpresso_ctx_fill_path"
let translate c x y = call c "translate" [| f x; f y |]
let scale c x y = call c "scale" [| f x; f y |]
let set_line_dash c dash = call c "setLineDash" [| Jv.of_array f dash |]

(* Styles *)
external color : Jstr.t -> style = "%identity"
let create_linear_gradient c x0 y0 x1 y1 : gradient =
  Jv.call c "createLinearGradient" [| f x0; f y0; f x1; f y1 |]
let create_radial_gradient c x0 y0 r0 x1 y1 r1 : gradient =
  Jv.call c "createRadialGradient" [| f x0; f y0; f r0; f x1; f y1; f r1 |]
let add_color_stop g offset color = call g "addColorStop" [| f offset; Jv.of_jstr color |]
external gradient_style : gradient -> style = "%identity"
let create_pattern c canvas repetition : pattern =
  Jv.call c "createPattern" [| jv canvas; Jv.of_string repetition |]
let set_pattern_matrix p m =
  call p "setTransform" [| Jv.new' (Jv.get Jv.global "DOMMatrix") [| Jv.of_array f m |] |]
external pattern_style : pattern -> style = "%identity"

(* Properties *)
external set_fill_style : ctx -> style -> unit = "texpresso_ctx_set_fill_style"
let set_stroke_style c s = Jv.set c "strokeStyle" s
external set_global_alpha : ctx -> float -> unit = "texpresso_ctx_set_global_alpha"
external set_composite' : ctx -> Jstr.t -> unit = "texpresso_ctx_set_composite"
(* (the operations are few: their texts made once) *)
let operations : Jstr.t Js.Strings.t = Js.Strings.create 16
let set_composite c op =
  let j = match Js.Strings.find_opt operations op with
    | Some j -> j
    | None -> let j = Jstr.v op in Js.Strings.replace operations op j; j in
  set_composite' c j
let set_line_width c w = Jv.set c "lineWidth" (f w)
let set_line_cap c cap = Jv.set c "lineCap" (Jv.of_string cap)
let set_line_join c join = Jv.set c "lineJoin" (Jv.of_string join)
let set_miter_limit c m = Jv.set c "miterLimit" (f m)
let set_line_dash_offset c o = Jv.set c "lineDashOffset" (f o)

(* Images *)
external image_of_canvas : canvas -> image = "%identity"
let image_width i = Jv.to_float (Jv.get i "width")
let image_height i = Jv.to_float (Jv.get i "height")
let image_bitmap (bytes : Brr.Tarray.uint8) : image Fut.or_error =
  match
    let blob = Jv.new' (Jv.get Jv.global "Blob") [| Jv.of_array Brr.Tarray.to_jv [| bytes |] |] in
    Jv.apply (Jv.get Jv.global "createImageBitmap") [| blob |]
  with
  | promise -> Js.await_js promise
  | exception Jv.Error e -> Fut.return (Error e)
let draw_image c i x y = call c "drawImage" [| i; f x; f y |]
let draw_image_part c i sx sy sw sh dx dy dw dh =
  call c "drawImage" [| i; f sx; f sy; f sw; f sh; f dx; f dy; f dw; f dh |]
let append el i = call (Brr.El.to_jv el) "append" [| i |]

(* Pixels *)
type image_data = Jv.t
let get_image_data c x y w h = Jv.call c "getImageData" [| f x; f y; f w; f h |]
let image_data_pixels d = Brr.Tarray.of_jv (Jv.get d "data")
let put_image_data c d x y = call c "putImageData" [| d; f x; f y |]
let set_clamped (a : Brr.Tarray.uint8_clamped) i v = Jv.Jarray.set (Brr.Tarray.to_jv a) i (f v)
