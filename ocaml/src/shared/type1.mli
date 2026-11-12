(** Type 1 fonts (PFB or PFA): encoding and glyph outlines, for the fonts
    of the DVI (fonts.ml); the outline commands are those of all the glyphs
    and paths drawn (render.ml, pdfcode.ml). Reference: Adobe Type 1 Font
    Format. *)

(** A command of an outline: move, line, cubic and quadratic curves (to
    the last point), close. *)
type command = M of float * float | L of float * float
             | C of float * float * float * float * float * float
             | Q of float * float * float * float  (** (of OpenType outlines, fonts.ml) *)
             | Z

val equal_command : command -> command -> bool
(** (NaN not equal to itself, as [( = )]) *)

type t = {
  encoding : string array;  (** the glyph names of the codes 0 to 255 *)
  units_per_em : float;     (** glyph units per em (from FontMatrix, normally 1000) *)
  outline : string -> command array option;
    (** of a glyph name, in glyph units, y up; None: no such glyph *)
}

(** The font of the bytes of a PFB or PFA file, or why it is not one. *)
val parse_type1 : Brr.Tarray.uint8 -> (t, string) result
