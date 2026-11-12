(** Color spaces, functions and shadings of PDF code (sh operator and
    shading patterns) for the interpreter of PDF code (pdfcode.ml) and the
    painter (render.ml), drawn with canvas gradients (see dvi_paint.c in
    texpresso, which delegates them to MuPDF).

    Supported: axial (type 2) and radial (type 3) shadings, with sampled
    (type 0, uncompressed), exponential (type 2) and stitching (type 3)
    functions. *)

(** A color space: n components; pattern for /Pattern and [/Pattern base],
    base being then the space of uncolored patterns; subtractive: the
    components of the initial color 1 (Separation, DeviceN). *)
type cs = { n : float; pattern : bool; subtractive : bool; base : cs option; to_rgb : float array -> float array }

(** The device space of n components. *)
val device_space : float -> cs

(** [load_color_space store ?resources cs]: the space of an object of PDF
    (a name of the resources' /ColorSpace, an array...). *)
val load_color_space : Pdfobj.store -> ?resources:Pdfobj.value -> Pdfobj.value -> cs

(** [paint_shading ?recolor ctx store shading]: paint a shading on ctx,
    whose transform maps the shading space. The area to paint is limited
    by the current clip (and the BBox of the shading). recolor maps its
    colors (CSS), for dark pages. *)
val paint_shading : ?recolor:(Jstr.t -> Jstr.t) -> Canvas.ctx -> Pdfobj.store -> Pdfobj.value -> unit
