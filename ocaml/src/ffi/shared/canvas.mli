(** Canvases, their 2D context and Path2D, as the renderer uses them
    (render.ml, shading.ml, images.ml): the methods of JavaScript one to one
    (Brr's C2d has no current path). Coordinates and lengths in canvas
    units. The canvases are Brr's ({!Brr_canvas.Canvas.t}). *)

type canvas = Brr_canvas.Canvas.t

(** A CanvasRenderingContext2D. *)
type ctx

(** A Path2D. *)
type path

(** A CanvasGradient. *)
type gradient

(** A CanvasPattern. *)
type pattern

(** What fills and strokes paint with: a CSS color, a gradient or a
    pattern. *)
type style

(** What drawImage draws: a canvas, an ImageBitmap. *)
type image

(** {1 Canvases} *)

val create_canvas : unit -> canvas
(** [document.createElement("canvas")] *)

val width : canvas -> float
val height : canvas -> float

val set_width : canvas -> float -> unit
(** (the width of a canvas is an integer: the value truncated) *)

val set_height : canvas -> float -> unit

val context : canvas -> ctx
(** [getContext("2d")] *)

val ctx_canvas : ctx -> canvas
(** The canvas of a context. *)

(** {1 Path2D} *)

val path : unit -> path
val path_move_to : path -> float -> float -> unit
val path_line_to : path -> float -> float -> unit
val path_bezier_curve_to : path -> float -> float -> float -> float -> float -> float -> unit
val path_quadratic_curve_to : path -> float -> float -> float -> float -> unit
val path_close : path -> unit

(** {1 The context} *)

val save : ctx -> unit
val restore : ctx -> unit
val begin_path : ctx -> unit
val close_path : ctx -> unit
val move_to : ctx -> float -> float -> unit
val line_to : ctx -> float -> float -> unit
val rect : ctx -> float -> float -> float -> float -> unit

(** [arc c x y r a0 a1] (angles in radians). *)
val arc : ctx -> float -> float -> float -> float -> float -> unit

(** Fill the current path, or [path]; [rule]: "nonzero" or "evenodd". *)
val fill : ?path:path -> ?rule:string -> ctx -> unit

val stroke : ?path:path -> ctx -> unit

(** Clip to the current path, or [path]; [rule] as for fill. *)
val clip : ?path:path -> ?rule:string -> ctx -> unit

val fill_rect : ctx -> float -> float -> float -> float -> unit

(** [set_transform c a b c d e f] *)
external set_transform : ctx -> float -> float -> float -> float -> float -> float -> unit
  = "texpresso_ctx_set_transform"

(** The transform of a matrix [| a; b; c; d; e; f |]. *)
external transform : ctx -> float array -> unit = "texpresso_ctx_transform"

(** Fill a path with the non-zero rule. *)
external fill_path : ctx -> path -> unit = "texpresso_ctx_fill_path"

val translate : ctx -> float -> float -> unit
val scale : ctx -> float -> float -> unit
val set_line_dash : ctx -> float array -> unit

(** {1 Styles} *)

external color : Jstr.t -> style = "%identity"
(** A CSS color. *)

val create_linear_gradient : ctx -> float -> float -> float -> float -> gradient
val create_radial_gradient : ctx -> float -> float -> float -> float -> float -> float -> gradient

(** [add_color_stop g offset css_color] *)
val add_color_stop : gradient -> float -> Jstr.t -> unit

external gradient_style : gradient -> style = "%identity"

(** [create_pattern c canvas repetition] ("repeat", "no-repeat"...). *)
val create_pattern : ctx -> canvas -> string -> pattern

(** [set_pattern_matrix p [| a; b; c; d; e; f |]]: its transform (a
    DOMMatrix of these). *)
val set_pattern_matrix : pattern -> float array -> unit

external pattern_style : pattern -> style = "%identity"

(** {1 Properties} *)

external set_fill_style : ctx -> style -> unit = "texpresso_ctx_set_fill_style"
val set_stroke_style : ctx -> style -> unit

external set_global_alpha : ctx -> float -> unit = "texpresso_ctx_set_global_alpha"

(** globalCompositeOperation, as a JavaScript string. *)
external set_composite' : ctx -> Jstr.t -> unit = "texpresso_ctx_set_composite"

(** globalCompositeOperation (a blend mode of CSS, or "source-over"...). *)
val set_composite : ctx -> string -> unit

val set_line_width : ctx -> float -> unit
val set_line_cap : ctx -> string -> unit
val set_line_join : ctx -> string -> unit
val set_miter_limit : ctx -> float -> unit
val set_line_dash_offset : ctx -> float -> unit

(** {1 Images} *)

external image_of_canvas : canvas -> image = "%identity"

val image_width : image -> float
val image_height : image -> float

val image_bitmap : Brr.Tarray.uint8 -> image Fut.or_error
(** [createImageBitmap(new Blob([bytes]))]: the picture of the bytes of a
    file (PNG, JPEG...). *)

(** [draw_image c image x y] *)
val draw_image : ctx -> image -> float -> float -> unit

(** [draw_image_part c image sx sy sw sh dx dy dw dh] *)
val draw_image_part :
  ctx -> image -> float -> float -> float -> float -> float -> float -> float -> float -> unit

val append : Brr.El.t -> image -> unit
(** [el.append(image)] (a canvas as an element). *)

(** {1 Pixels} *)

(** An ImageData. *)
type image_data

(** [get_image_data c x y w h] *)
val get_image_data : ctx -> float -> float -> float -> float -> image_data

(** The pixels, RGBA. *)
val image_data_pixels : image_data -> Brr.Tarray.uint8_clamped

(** [put_image_data c data x y] *)
val put_image_data : ctx -> image_data -> float -> float -> unit

val set_clamped : Brr.Tarray.uint8_clamped -> int -> float -> unit
(** [a[i] = v]: rounded to the nearest (ties to even), clamped to 0..255,
    as the array does. *)
