(** The 2D context of canvases and Path2D, as the renderer uses them
    (render.ml, shading.ml): the methods of JavaScript one to one (Brr's
    C2d has no current path). Coordinates and lengths in canvas units. *)

(** A CanvasRenderingContext2D. *)
type ctx = Jv.t

(** A Path2D. *)
type path = Jv.t

(** A CanvasGradient. *)
type gradient = Jv.t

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
val create_linear_gradient : ctx -> float -> float -> float -> float -> gradient
val create_radial_gradient : ctx -> float -> float -> float -> float -> float -> float -> gradient

(** [add_color_stop g offset css_color] *)
val add_color_stop : gradient -> float -> Jstr.t -> unit

(** {1 Properties} *)

(** [set c name v]: any property. *)
val set : ctx -> string -> Jv.t -> unit

(** A CSS color, a gradient or a pattern. *)
external set_fill_style : ctx -> Jv.t -> unit = "texpresso_ctx_set_fill_style"

external set_global_alpha : ctx -> float -> unit = "texpresso_ctx_set_global_alpha"

(** globalCompositeOperation, as a JavaScript string. *)
external set_composite' : ctx -> Jstr.t -> unit = "texpresso_ctx_set_composite"

(** globalCompositeOperation (a blend mode of CSS, or "source-over"...). *)
val set_composite : ctx -> string -> unit

val set_line_width : ctx -> float -> unit
val set_miter_limit : ctx -> float -> unit
val set_line_dash_offset : ctx -> float -> unit
