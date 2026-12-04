(** Scanning and interpretation of XDV (XeTeX) and DVI (LuaTeX) files,
    after texpresso's dvi_interp.c and incdvi.c: the pages of the output of
    the engine, for the viewer (render.ml), and their tags for the places
    of the glyphs (tags.ml).

    In XDV, the operation 250 (BEGIN_REFLECT in DVI, which XeTeX does not
    write) carries the tags of an engine with an input clock (TeXpresso's
    compartment): the context of the next native word, its runs of
    consecutive tags; a single run of length 0 opens a run of tags for the
    characters of TFM fonts set after it. In DVI (version 2), where 250 is
    not an operation, it carries the tags of the LuaTeX engine, in the same
    format. *)

type bytes = Brr.Tarray.uint8

(** {1 Scanning} *)

(** In bp. *)
type size = { width : float; height : float }

(** The action of a link annotation: a URI, or a named destination. *)
type action = Uri of Jstr.t | Dest of Jstr.t

(** The tags of a page (operation 250): runs [first, end) of consecutive
    tags, flat, and the contexts of macro calls. *)
type page_tags = { runs : int array; contexts : int array }

(** A page, once its EOP has been seen: [start, end_) its bytes, counts
    the \count0-9 of its BOP; colors, the state of the color stacks at its
    beginning (they persist across pages); size, in bp (the last one
    specified, letter by default); dests, the names of its destinations
    (hyperref); link, the arguments of a link started on a previous page;
    data, bytes it was read from, those of the output from offset base
    (all of the output it was read from, base 0; its own, from start, for
    a page edited by the overlay). *)
type page = {
  start : int; end_ : int; counts : int array; colors : Color.t; size : size;
  dests : Jstr.t list; link : string option; tags : page_tags;
  data : bytes; base : int;  (** bytes of the output from offset base, read at their offsets in it *)
}

(** The pages of a document: a persistent vector (pvec.ml); the
    documents of the scanner share the pages they have in common. *)
module Pages : Pvec.S with type leaf = page array

(** Maps by id (the font table). *)
module Ids : Map.S with type key = int

(** The document scanned so far: the preamble (version 0 and default
    units when not seen yet), the pages complete, the fonts defined (by
    id, at the end of its pages: persistent, those of the documents before
    a rollback stay), the PDF objects of the specials (the store, shared
    by the documents of a scanner: drawn with the latest values);
    complete: up to the postamble. *)
type doc = {
  version : int; num : float; den : float; mag : float;
  pages : Pages.snap; fonts : Fonts.def Ids.t; store : Pdfobj.store; complete : bool;
}

val page_count : doc -> int

val page : doc -> int -> page
(** [page doc i], i < page_count doc *)

val set_page : doc -> int -> page -> doc
(** Another document, page i replaced (O(log pages)) *)

(** Incremental scan of a growing (and sometimes rolled back) XDV file,
    after texpresso's incdvi: the pages, font definitions and PDF objects
    found so far are kept, and an update rescans only from the last page
    not affected by the change. The store specials of a page are applied at
    its EOP: a page being written does not touch the store. *)
type scanner

val create_scanner : unit -> scanner

(** [update ?changed_from scanner bytes]: the document of the bytes now
    (read at once: the bytes may be written over after it, see Output.data).
    changed_from: the offset of the first byte
    that may differ from those of the last update (by default, found by
    comparing them). Each page has a copy of its bytes, each form of
    its. *)
val update : ?changed_from:int -> scanner -> bytes -> doc

(** The pages the last update kept from the document before (the same
    records); those after: scanned again. *)
val kept_pages : scanner -> int

(** Size of a DVI unit in big points (1/72 in). *)
val unit_in_bp : doc -> float

(** The XDV without the tags of an engine with an input clock (operations
    250), for another reader (xdvipdfmx, where 250 is BEGIN_REFLECT): the
    pointers that the bytes removed shift are recomputed. The bytes
    themselves when there are none. *)
val strip_tags : bytes -> bytes

(** {1 Interpretation} *)

type rect = { mutable x0 : float; mutable x1 : float; mutable y0 : float; mutable y1 : float }

(** A link: its action and rects in bp, y down from the top of the page,
    one per line. *)
type link = { action : action option; rects : rect Dynarray.t }

(** A destination: its point on the page, in bp. *)
type dest = { dx : float; dy : float }

(** A glyph of the page with the tag of its character, in bp, y down: its
    context (of macro call), its word and glyph in it, the character of the
    word (of its tags) it shows, its box and baseline; and where it comes
    from: the operation at [pos, dend) of the bytes; code (the character,
    or the glyph id), font; width for TFM characters (nan for native
    words), index in the word for native words (0 for TFM characters);
    word: of a native word (XDV glyphs). *)
type tagged = { tag : int; context : int; tword : int; tglyph : int; character : int;
                tx0 : float; ty0 : float; tx1 : float; ty1 : float; baseline : float;
                pos : int; dend : int; code : int; dfont : Fonts.def option; dwidth : float;
                index : int; word : bool }

(** A page interpreted: its size in bp, the display list (pdfcode.ml), in
    bp, y down, origin at the top-left corner; links, destinations (in the
    order they were defined), tagged glyphs. *)
type result = {
  pwidth : float; pheight : float; items : Pdfcode.item Dynarray.t; plinks : link array;
  pdests : (Jstr.t * dest) list; ptagged : tagged array;
}

(** [interpret_page doc index metrics]: interpret one page (its data). metrics
    def: the metrics of a TFM font, or None if unknown (characters then
    have zero width). Not draw: items empty (a layout: the rest is the
    same). vf: the virtual font of a TFM font, if it has one (Fonts.vf):
    its characters drawn as their packets say (without: nothing drawn for
    them). Raises on malformed DVI (see error_message). *)
val interpret_page : ?draw:bool -> ?vf:(string -> Vf.t option) -> doc -> int ->
  (Fonts.def -> Fonts.metrics option) -> result

(** The message of an error of the scan or the interpretation, if it is
    one. *)
val error_message : exn -> string option

(** {1 Operations} (overlay.ml patches pages) *)

val set1 : int
val right4 : int
val xdv_glyphs : int
val xdv_text_glyphs : int

(** An operation of glyphs at [gpos, gend): its width, the places of its
    glyphs (DVI units, from where it starts), their ids *)
type glyphs = { gpos : int; gend : int; width : int; dx : int array; dy : int array; ids : int array }

val read_glyphs : ?base:int -> bytes -> int -> glyphs option
(** That at an offset of the bytes (those of the output from offset base,
    default 0); None if there is none, or truncated *)
