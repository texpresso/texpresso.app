(** opentype.js (vendor/opentype.module.js, imported when first needed):
    OpenType and TrueType fonts, their glyphs and their cmap. *)

(** A Font. *)
type font

(** A Glyph. *)
type glyph

val parse : Brr.Tarray.Buffer.t -> font Fut.or_error
(** [opentype.parse(buffer)]. Error: opentype.js could not be loaded, or
    the font not read. *)

val num_glyphs : font -> int
val units_per_em : font -> float

val kerning : font -> int -> int -> float
(** [font.getKerningValue(left, right)]: the kerning of a pair of glyph
    ids, in font units (GPOS pairs of the default script, else the kern
    table); 0 when none, or opentype.js fails. *)

val glyph : font -> int -> glyph
(** [font.glyphs.get(id)] *)

val advance_width : glyph -> float
(** In font units: NaN when the glyph has none (undefined), 0 when null. *)

val has_advance_width : glyph -> bool
(** Not null nor undefined. *)

(** A command of the path of a glyph (font units, y up). *)
type command =
  | Move of float * float
  | Line of float * float
  | Curve of float * float * float * float * float * float  (** x1 y1 x2 y2 x y *)
  | Quad of float * float * float * float  (** x1 y1 x y *)
  | Close

val commands : glyph -> command array
(** [glyph.path.commands] (a type not M, C, Q nor Z: a line). *)

(** The glyph ids of the code points of a font (glyphIndexMap of the
    cmap table: none when it has none). *)
type cmap

val cmap : font -> cmap

val cmap_entries : cmap -> (Jstr.t * int) array
(** [Object.entries(map)]: the code points (as their keys, decimal) and
    their glyphs. *)

val cmap_glyph : cmap -> int -> int
(** The glyph of a code point, 0 when none. *)
