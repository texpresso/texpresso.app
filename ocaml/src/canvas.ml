(* The 2D context of canvases and Path2D, as the renderer uses them: the
   methods of JavaScript one to one (Brr's C2d has no current path) *)

type ctx = Jv.t
type path = Jv.t
type gradient = Jv.t

let call o m args = ignore (Jv.call o m args)
let f = Jv.of_float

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
let set_transform c a b cc d e ff = call c "setTransform" [| f a; f b; f cc; f d; f e; f ff |]
(* The transform of a matrix [| a; b; c; d; e; f |] *)
external transform : ctx -> float array -> unit = "texpresso_ctx_transform"
(* The path filled with the non-zero rule *)
external fill_path : ctx -> path -> unit = "texpresso_ctx_fill_path"
let translate c x y = call c "translate" [| f x; f y |]
let scale c x y = call c "scale" [| f x; f y |]
let set_line_dash c dash = call c "setLineDash" [| Jv.of_array f dash |]
let create_linear_gradient c x0 y0 x1 y1 : gradient =
  Jv.call c "createLinearGradient" [| f x0; f y0; f x1; f y1 |]
let create_radial_gradient c x0 y0 r0 x1 y1 r1 : gradient =
  Jv.call c "createRadialGradient" [| f x0; f y0; f r0; f x1; f y1; f r1 |]
let add_color_stop g offset color = call g "addColorStop" [| f offset; Jv.of_jstr color |]

(* Properties *)
let set c name v = Jv.set c name v
external set_fill_style : ctx -> Jv.t -> unit = "texpresso_ctx_set_fill_style"
external set_global_alpha : ctx -> float -> unit = "texpresso_ctx_set_global_alpha"
external set_composite' : ctx -> Jstr.t -> unit = "texpresso_ctx_set_composite"
(* (the operations are few: their texts made once) *)
let operations : (string, Jstr.t) Hashtbl.t = Hashtbl.create 16
let set_composite c op =
  let j = match Hashtbl.find_opt operations op with
    | Some j -> j
    | None -> let j = Jstr.v op in Hashtbl.replace operations op j; j in
  set_composite' c j
let set_line_width c w = set c "lineWidth" (f w)
let set_miter_limit c m = set c "miterLimit" (f m)
let set_line_dash_offset c o = set c "lineDashOffset" (f o)
