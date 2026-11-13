(** The spaces of the overlay (overlay.ml): those TeX keeps, the width of
    those of a line, and lines kept as wide as they were. *)

open Overlay_types

val round : float -> float

val literal_spaces : record -> text -> glyph -> int -> bool
(** [literal_spaces record base g0 at]: whether TeX keeps the spaces of the
    text at the line of g0 (verbatim, listings), from the lines of the page
    near it, else from the environment at offset at of the text *)

val line_space : record -> text -> glyph -> font -> float -> float
(** [line_space record base g0 font s]: the width of a space on the line of
    g0 (DVI units; s: bp per unit), as TeX set it, else the font's *)

val justify :
  font:(Fonts.def option -> font option) -> record -> text -> float -> place list ->
  (int * int * int list) list ref -> unit
(** [justify ~font record base s edited cuts]: the lines of the places
    edited kept as wide as they were, as if TeX broke the lines at the same
    places: moves added to cuts *)
