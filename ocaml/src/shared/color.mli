(** Colors: the color specials of the DVI, with their stacks persisting
    across pages like in dvipdfmx (see texpresso/src/dvi/dvi_color.c), for
    the scanner and the interpreter of pages (xdv.ml); the conversion of
    PDF colors to CSS (pdfcode.ml, shading.ml, render.ml); the colors of
    the pages in a dark theme (the preview).

    - the main stack: "color push C", "color pop", "color C" (clears the
      stack), "pdf:bcolor C [S]" (push), "pdf:scolor C [S]" (set),
      "pdf:ecolor" (pop);
    - pdfcolorstacks: "pdfcolorstackinit N [page] [direct] (literal)", then
      "pdfcolorstack N push (literal)", "pop", "set (literal)", "current".

    Parsing starts from the current color, so that a literal setting only
    the fill color keeps the stroke color. *)

(** r, g, b in [0, 1]. *)
type rgb = float array

(** A color of the stacks (None for one: the default, black). *)
type color = { fill : rgb; stroke : rgb }

(** The components of a gray, rgb or cmyk color (1, 3 or 4 of them), as
    rgb. *)
val components_to_rgb : float array -> rgb

(** "rgb(r,g,b)", components 0 to 255. *)
val css_color : rgb -> string

(** The stacks, at a point of the document. *)
type t

val create : unit -> t

(** A copy, to go on from (the stacks are shared by the pages). *)
val clone : t -> t

(** [special t text]: interpret a special. true if it is a color special,
    after updating current (or code); false otherwise. *)
val special : t -> Jstr.t -> bool

(** The color set by the last special, None: the default. *)
val current : t -> color option

(** The PDF code of the last special when it is not a color (a stack of
    transparency), for the renderer to run, or None. *)
val code : t -> Jstr.t option

(** The color at the beginning of a page: the main stack, then the stacks
    declared with "page". *)
val page_color : t -> color option

(** The PDF code that is not a color at the beginning of a page: that of
    the stacks declared with "page". *)
val page_code : t -> Jstr.t list

(** [dark_palette bg fg]: the colors of the pages in a dark theme: white
    made bg, black fg (CSS colors), the lightness of the others inverted
    with their hue kept (an inversion, then a hue rotation of 180° as CSS's
    hue-rotate). A function of CSS colors (rgb() or rgba(), as css_color
    and the fonts make them; others kept), with its key; None when bg or fg
    is not rgb(). *)
val dark_palette : Jstr.t -> Jstr.t -> ((Jstr.t -> Jstr.t) * string) option
