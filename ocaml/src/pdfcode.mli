(** Graphic state and interpretation of PDF code (pdf:code, pdf:literal...,
    form XObjects, patterns), producing the display list items of a page
    that render.ml paints; the interpreter of DVI (xdv.ml) goes through it
    for its graphics. A port of dvi_gstate.c, dvi_pdfcode.c, dvi_paint.c
    and dvi_xobject.c of texpresso.

    The ctm of the graphic state maps user space (bp, y up) to the page
    (bp, y down, origin at the top-left). *)

(** {1 Matrices} *)

(** [|a; b; c; d; e; f|]: (x, y) → (a x + c y + e, b x + d y + f). *)
type matrix = float array

val identity : matrix

(** [compose m1 m2] applies m1 first (fz_concat). *)
val compose : matrix -> matrix -> matrix

(** None when not invertible. *)
val invert : matrix -> matrix option

val translate : float -> float -> matrix
val scale : float -> float -> matrix

(** In degrees, counterclockwise (y up). *)
val rotate : float -> matrix

(** [pre_translate m x y]: the translation, then m. *)
val pre_translate : matrix -> float -> float -> matrix

(** {1 Display lists} *)

type cmd = Type1.command

(** r, g, b in [0, 1]. *)
type rgb = float array

(** The graphic state. *)
type gs = {
  mutable ctm : matrix;  (** user space → the page *)
  mutable line_width : float;
  mutable line_cap : float;
  mutable line_join : float;
  mutable miter_limit : float;
  mutable dash : float array;
  mutable dash_phase : float;
  mutable fill : rgb;
  mutable stroke : rgb;
  mutable fill_cs : Shading.cs;
  mutable stroke_cs : Shading.cs;
  mutable fill_pattern : Pdfobj.dict option;
  mutable stroke_pattern : Pdfobj.dict option;
  mutable fill_alpha : float;
  mutable stroke_alpha : float;
  mutable blend : string;
  mutable clip_depth : int;  (** the clips pushed (items Clip) *)
  mutable color_locked : bool;  (** (in an uncolored pattern cell) the color specials do not apply *)
}

(** A point of DVI space. *)
type point = { h : float; v : float; }

(** The registers of DVI (floats only: unboxed, changed in place without
    allocating). *)
type registers = {
  mutable h : float;
  mutable v : float;
  mutable w : float;
  mutable x : float;
  mutable y : float;
  mutable z : float;
}

(** The interpretation state of a content (page, form or pattern cell).
    DVI contents have the registers, the font and the origin (see xdv.ml). *)
type state = {
  mutable gs : gs;
  gs_stack : gs Dynarray.t;
  (** q/Q, pdf:btrans/etrans...: its records are reused, those below
      gs_depth are saved (see {!gs_push}, {!gs_pop}) *)
  mutable gs_depth : int;
  base : matrix;  (** the default coordinate space, for patterns *)
  resources : Pdfobj.value;  (** the resource dictionary of the content (Null for pages) *)
  regs : registers;
  reg_stack : registers Dynarray.t;  (** DVI push/pop, as gs_stack *)
  mutable reg_depth : int;
  mutable font : Fonts.def option;
  mutable origin : point;
  mutable origin_stack : point list;
}

(** Items of the display list (paths in the coordinates their ctm maps).
    paint: a CSS color, and a pattern: tiling (items in pattern space) or
    shading. *)
type paint = { color : string; pattern : pattern option; }
and pattern =
    Tiling of { items : item Dynarray.t; bbox : float array; xstep : float;
      ystep : float; ptm : matrix;
    }
  | Shading_pattern of { shading : Pdfobj.value; ptm : matrix; }
and item =
    Fill of { path : cmd array; even_odd : bool; ctm : matrix; paint : paint;
      alpha : float; blend : string;
    }
  | Stroke of { path : cmd array; ctm : matrix; paint : paint; alpha : float;
      blend : string; width : float; cap : float; join : float;
      miter : float; dash : float array; phase : float;
    }
  | Glyph of { font : Fonts.def; glyph : int; lin : float array; x : float; y : float;
      color : rgb; alpha : float; blend : string;
    }
  (** its ctm: [[| lin.(0); lin.(1); lin.(2); lin.(3); x; y |]], lin shared by
      the glyphs drawn in the same graphic state (not to be changed) *)
  | Image of { ctm : matrix; file : string; xf : Pdfobj.xform;
      alpha : float;
    }
  | Shade of { shading : Pdfobj.value; ctm : matrix; alpha : float;
      blend : string;
    }
  | Clip of { path : cmd array; even_odd : bool; ctm : matrix; }  (** pushes a clip *)
  | Group of { alpha : float; blend : string; }  (** pushes a transparency group *)
  | Mask of { items : item Dynarray.t; luminosity : bool; backdrop : rgb; }  (** pushes a soft mask *)
  | Pop  (** pops the last clip, group or mask *)

(** Where the items drawn go: a display list ({!into}), or nowhere (a
    layout: only the glyphs' tags, the links...). glyph: a Glyph, its fields
    given, so that none is made when it goes nowhere. *)
type sink = {
  emit : item -> unit;
  glyph : Fonts.def -> int -> float array -> float -> float -> rgb -> float -> string -> unit;
}

(** The items, added to a display list. *)
val into : item Dynarray.t -> sink

(** The items, dropped. *)
val nowhere : sink

(** The context of interpretation, shared by a page and its sub-contents. *)
type context = {
  store : Pdfobj.store;
  mutable out : sink option;
    (** where the items drawn go, None when nothing is drawn (the content
        of a form being recorded) *)
  mutable path : cmd Dynarray.t;
  mutable path_clip : int;  (** the current path, and pending clipping (W / W* ) *)
  mutable replay_depth : int;  (** nesting of forms and patterns *)
  mutable replay_dvi : state -> Pdfobj.dvi -> unit;  (** interpret a form recorded from DVI *)
  mutable patterns :
    (Pdfobj.dict * item Dynarray.t Js.Strings.t) list;  (** pattern → color → cell *)
}

(** An error of PDF code or of a special (its message). *)
exception Error of string

(** A warning in the console, once per message. *)
val warn_once : string -> unit

val copy_gs : gs -> gs

(** Set the colors from the color stacks (None: black). *)
val set_stack_color : gs -> Color.color option -> unit

(** [new_state ctm base resources] *)
val new_state : matrix -> matrix -> Pdfobj.value -> state

(** [new_context store replay_dvi]: drawing. *)
val new_context : Pdfobj.store -> (state -> Pdfobj.dvi -> unit) -> context

(** Add an item to the display list, if drawing. *)
val emit : context -> item -> unit

(** q: false on overflow (256). *)
val gs_push : state -> bool

(** Q, popping the clips of the state: false on underflow. The state
    saved is copied into the current one, in place. *)
val gs_pop : context -> state -> bool

(** The stack of graphic states, copied, and set back (around a form
    recorded, which may change it). *)
val save_gs_stack : state -> gs array
val restore_gs_stack : state -> gs array -> unit

(** DVI push and pop (nothing popped when the stack is empty). *)
val push_registers : state -> unit
val pop_registers : state -> unit

(** [rect_path x0 y0 x1 y1] *)
val rect_path : float -> float -> float -> float -> cmd array

(** [draw_xobject ?xf dc st xobj ctm]: draw a XObject of the store (form or
    named image); xf is the transformation of pdf:uxobj, if any. *)
val draw_xobject : ?xf:Pdfobj.xform -> context -> state -> Pdfobj.dict -> matrix -> unit

(** Interpret PDF code (bytes) in a state. *)
val run_pdf_code : context -> state -> string -> unit

(** Fill a path (rules), keeping the current path. *)
val fill_path : context -> state -> cmd array -> unit
