(** The fonts of the DVI, for the interpreter of pages (xdv.ml: metrics),
    the painter (render.ml: glyphs) and the overlay of the edits
    (overlay.ml: cmaps).

    - TFM fonts (fnt_def): widths from <name>.tfm, outlines from the Type 1
      font given by pdftex.map (with optional re-encoding, slant and
      extend), or <name>.pfb when there is no map entry.
    - Native fonts (XeTeX): OpenType/TrueType files, parsed with
      opentype.js (vendor/, loaded when first needed). *)

(** {1 Definitions} *)

(** Font definitions of the XDV (xdv.ml): TFM fonts, and XeTeX's native
    fonts. Sizes in DVI units. *)
type tfm_def = {
  id : int; checksum : int32; scale : int; design_size : int; name : string;
  opentype : bool;  (** LuaTeX's OpenType fonts, "[file]": their characters are glyph ids *)
}

type native_def = {
  id : int; size : int; flags : int; name : string; index : int;
  rgba : int32 option; extend : int; slant : int; embolden : int;
}

type def = Tfm of tfm_def | Native of native_def

val def_name : def -> string
val equal_def : def -> def -> bool

(** Tables by definition (a font is looked up for each glyph). *)
module Defs : Hashtbl.S with type key = def

(** {1 Loading} *)

(** The fonts loaded. *)
type t

(** [create load_file]: load_file name, a future of the bytes of a file or
    None. *)
val create : (string -> Brr.Tarray.uint8 option Fut.t) -> t

(** Load what is needed to interpret pages: metrics of all TFM fonts (of
    LuaTeX's OpenType fonts, the advances of their glyphs), and their
    virtual fonts, with the fonts those use. *)
val prepare_metrics : t -> def list -> unit Fut.t

(** Load what is needed to draw the given fonts. *)
val prepare_faces : t -> def list -> unit Fut.t

(** {1 Metrics and glyphs} *)

(** The width of a code at a scale (both in DVI units), the interword glue
    at a scale, the kern of a pair of codes at a scale (Tfm.t; zero for
    LuaTeX's OpenType fonts). *)
type metrics = { width : int -> float -> float; glue : float -> float * float * float * float; kern : int -> int -> float -> float }

(** The virtual font of a TFM font, loaded by prepare_metrics, or None
    (the font has none). *)
val vf : t -> string -> Vf.t option

(** The metrics of a font loaded by prepare_metrics, or None. *)
val metrics : t -> def -> metrics option

(** The characters and glyphs of a native font. *)
type cmap = {
  cmap_units_per_em : float;
  glyph : int -> int;          (** of a code point, or 0 *)
  char : int -> int;           (** of a glyph id, or -1 *)
  advance : int -> float;      (** in font units *)
  kern : int -> int -> float;  (** of a pair of glyphs, in font units *)
}

(** The characters and glyphs of a native font already loaded (by a page
    drawn), by its name, or None. *)
val cmap : t -> string -> cmap option

(** What setting text needs of a font (overlay.ml), in DVI units: the code
    of the glyph of a code point (0: none), the code point of a code (-1:
    none), the advance of a code, the interword space, its glue (space,
    stretch, shrink, extra space after a sentence: TFM's parameters, else
    XeTeX's), the kern of a pair of codes. *)
type text_font = {
  code : int -> int;
  char : int -> int;
  advance : int -> float;
  space : float;
  glue : float * float * float * float;
  kern : int -> int -> float;
}

val text_font : t -> def -> text_font option
(** Of a font known (its metrics, or its cmap, loaded): None until then *)

(** A glyph: its path in glyph units (y up), the bounds (None: empty), the
    matrix [a, b, c, d] to DVI units (y down), and the color. *)
type glyph = { gpath : Canvas.path; gbox : float array option; matrix : float array; gcolor : string option }

(** [glyph t def id]: of a font loaded by prepare_faces, or None. Made
    once per face: shared, not to be changed. *)
val glyph : t -> def -> int -> glyph option

(** [glyph_box t def id]: the bounds of a glyph in DVI units (y down)
    [x0, y0, x1, y1]: None when its face is not loaded, Some None when it
    draws nothing. *)
val glyph_box : t -> def -> int -> float array option option

(** [transform_box box m e f]: the bounds of box [x0, y0, x1, y1]
    transformed by [[| m.(0); m.(1); m.(2); m.(3); e; f |]]. *)
val transform_box : float array -> float array -> float -> float -> float array
