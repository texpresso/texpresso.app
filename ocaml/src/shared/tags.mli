(** Tags: the places in the sources of the glyphs of the preview, exactly,
    from the input clock of the engine (engine/src/rmain.c): for the
    preview (source of a click, the caret, selections: app_tags.ml), the
    outline (outline.ml) and the overlay of the edits (overlay.ml).

    Each character the engine reads gets a position of its clock, a tag;
    the XDV carries the tags of the glyphs (xdv.ml: page.ptagged). The
    engine posts the log of the clock on three channels (CHAN_CLOCK,
    CHAN_FILES, CHAN_CALLS in rmain.c), which grow and roll back like the
    XDV:
    - the log: an entry (clock, file, offset, parent, version) wherever the
      positions stop following the bytes of a file: a line of a file takes
      as many positions as its bytes, and a character of a line is the
      position of the line plus its index in the line (in code points);
      version: that of the texts it was read in, its offsets moved with the
      edits since (edits.ml);
    - the names of the files, by serial;
    - the contexts of the macro calls, (parent, tag): a glyph made by a
      macro of the distribution is placed at the call made in the sources.

    Positions are lines from 1 and columns in code points from 0. Files are
    named by their paths (resolve: the name TeX was given, [\input{chapter}],
    to that of the project, chapter.tex). text_of path gives the bytes
    (UTF-8) of a file of the project as last sent to the engine, or None. *)

(** Infinity of the clock (max_int). *)
val inf : int

(** A glyph of a page, in bp (y down): its tag, and the context of the
    macro call that made it (0: none). *)
type glyph = {
  x0 : float; x1 : float; y0 : float; y1 : float; baseline : float;
  tag : int; context : int;
}

(** An entry of the log: from position clock on, the bytes of file (its
    serial) from offset, read in version of its text. *)
type entry = { clock : int; file : int; offset : int; parent : int; version : int }

(** A macro call: the context it was made in, and its tag. *)
type call = { parent : int; tag : int }

type place = { file : Jstr.t; line : int; mutable column : int }

type rect = { x0 : float; x1 : float; y0 : float; y1 : float }

(** A caret: its rectangles on a page, exact (at a glyph of the character)
    or not (after the nearest one placed), and the glyph it is before. *)
type caret = { page : int; rects : rect list; exact : bool; g : glyph option }

(** A page and its glyphs. *)
type page = { index : int; glyphs : glyph array }

(** A point of a page (bp): of the glyphs as near a place, the one nearest
    it (where the caret was, or a click). *)
type hint = { page : int; x : float; y : float }

(** The tags of a page of the scanner: runs [first, end) of consecutive
    tags, flat, and the contexts of macro calls. *)
type page_tags = Xdv.page_tags = { runs : int array; contexts : int array }

(** The entries of a file in the log, by where they read it (stretches). *)
type file_entries = private {
  entries : int Dynarray.t;  (** in order *)
  offsets : int Dynarray.t;
  versions_of : int Dynarray.t;
  buckets : int Dynarray.t Dynarray.t;  (** by offset / 2048 in the text of their version *)
  long : int Dynarray.t;  (** those that read more than 16 KB (whose end is known) *)
  versions : int Js.Ints.t;  (** version → how many entries *)
}

(** The clock (read only outside). *)
type t = private {
  resolve : Jstr.t -> Jstr.t;
  edits : Edits.t option;
  mutable clock : Brr.Tarray.uint8;  (** the log: entries of 20 bytes, read when used ({!entry}) *)
  mutable n_log : int;
  oldest : int Dynarray.t;
  mutable files : Jstr.t array;  (** by serial *)
  mutable call_bytes : Brr.Tarray.uint8;  (** the calls: 8 bytes each ({!call}) *)
  mutable n_calls : int;
  mutable end_ : int;  (** the end of the clock: past the last entry, unknown (inf) *)
  mutable serial : int;  (** the updates that changed the log or the calls *)
  changes : (int * int * int) Dynarray.t;
  page_last : (page_tags * int) option Dynarray.t;
  (** by page: its last tag, while the page is the same (pages_of) *)
  by_file : file_entries Dynarray.t;  (** by file: its entries of the log *)
  mutable indexed : int;  (** the entries in by_file *)
}

(** The entry i of the log (of n_log) *)
val entry : t -> int -> entry

(** The call c (of n_calls) *)
val call : t -> int -> call

(** [changed_since t serial]: the first entry of the log and the first
    call changed (read again, or added) by the updates after serial
    (max_int: none). *)
val changed_since : t -> int -> int * int

(** [create ?resolve ?edits ()]: resolve name, the path of a file of the
    clock; edits, those of the texts sent, to move the places read before. *)
val create : ?resolve:(Jstr.t -> Jstr.t) -> ?edits:Edits.t -> unit -> t

(** [update t clock files calls]: the bytes of the channels; clock_from,
    files_from, calls_from: the first offset of each that changed since the
    last update (default 0: all), the entries before it kept. *)
val update :
  ?clock_from:int -> ?files_from:int -> ?calls_from:int ->
  t -> Brr.Tarray.uint8 -> Brr.Tarray.uint8 -> Brr.Tarray.uint8 -> unit

(** No entry. *)
val empty : t -> bool

(** The entry of the log for a tag (-1: before the first). *)
val entry_of : t -> int -> int

(** The end of the entry i: the clock of the next one, or end_. *)
val entry_end : t -> int -> int

(** The file of an entry, or None (undefined). *)
val file_of : t -> entry -> Jstr.t option

(** [offset_of ?target t i tag]: the offset of tag, in the entry i, in
    version target of its file (the last sent by default): -1 if an edit
    replaced it. *)
val offset_of : ?target:int -> t -> int -> int -> int

(** The place of a glyph: of its tag, or of the innermost macro call made
    in the project (the text made by macros of the distribution). Text read
    before the call it was made in (a definition: a macro of a style file,
    a shorthand set at \\begin\{document\}) is placed at that call, and so
    on outwards. *)
val place_of_glyph : ?shown:(Jstr.t -> bool) -> t -> glyph -> (Jstr.t -> Brr.Tarray.uint8 option) -> place option
(** The place of a glyph: of its tag, or of the innermost macro call made in
    the project (text made by the macros of the distribution). With shown,
    a place in a file not shown is skipped for the next one out: the macro
    calls the glyph was made in, innermost first, then the places that read
    its file (\\input); none shown: as without. *)

(** A frame of the stack of a glyph: the glyph itself (its tag), a macro
    call it was made in, a place that read the file of the outermost call
    (\input). file and offset of the tag in the clock (None, -1: unknown);
    at, its place when the file is one of the project. *)
val line_of : Brr.Tarray.uint8 -> int -> int
(** [line_of data offset]: the line (from 1) of the byte offset of the text
    data (by the starts of its lines, counted once by text) *)

val spliced : Brr.Tarray.uint8 -> Brr.Tarray.uint8 -> int -> unit
(** [spliced before now from]: the text now is before with bytes from
    offset from on changed (a patch): the starts of its lines before from,
    counted in before, kept for now (counted once by text: a line of a book
    asked after each key) *)

val place_at : Jstr.t -> Brr.Tarray.uint8 -> int -> place option
(** [place_at file data offset]: the place of a byte offset in the text
    data of file (None: offset < 0) *)

type frame_kind = Glyph | Call | Input
type frame = { kind : frame_kind; tag : int; file : Jstr.t option; offset : int; at : place option }

(** [stack t glyph text_of]: the glyph, its macro calls innermost first,
    then the \input places outwards *)
val stack : t -> glyph -> (Jstr.t -> Brr.Tarray.uint8 option) -> frame list

(** The glyph nearest to a point of a page (in bp) *)
val nearest : glyph array -> float -> float -> glyph option

(** [source_at ?caret t glyphs x y text_of]: the source of the glyph of a
    page nearest to a point of it (in bp). With caret, the place of a caret
    there: after the character of the glyph when the point is on its right
    half (a glyph of the text itself, not made by a macro). *)
val source_at :
  ?caret:bool -> ?shown:(Jstr.t -> bool) -> t -> glyph array -> float -> float -> (Jstr.t -> Brr.Tarray.uint8 option) ->
  place option
(** (shown: see {!place_of_glyph}) *)

(** [caret ?hint t pages file line column text_of]: the caret at line,
    column of file, on pages (the page wanted first): before the glyph of
    the character there, or after the glyph before it (the end of a word,
    of a line). The same text may be there several times (a macro writing
    its argument twice, its definition used here and there): of the glyphs
    as near the place, the one nearest hint, else the first. A blank or the
    end of a line placed nowhere exactly (minted's code): after the
    nearest character before it that is placed, else before the next one,
    over blanks only. *)
val caret :
  ?hint:hint -> t -> page list -> Jstr.t -> int -> int -> (Jstr.t -> Brr.Tarray.uint8 option) -> caret option

(** [pages_of t pages file line0 line1 text_of]: the indices of the pages
    (of the scanner) showing lines line0 to line1 of file: those with a tag
    of them, or a macro call made in them. *)
val page_near :
  t -> page_tags option array -> Jstr.t -> int -> int -> (Jstr.t -> Brr.Tarray.uint8 option) -> int option
(** The page showing line of file nearest to current (as pages_of) *)

val pages_of :
  t -> page_tags option array -> Jstr.t -> int -> int -> (Jstr.t -> Brr.Tarray.uint8 option) -> int list

(** [range_rects t glyphs file line0 column0 line1 column1 text_of]: the
    rectangles of the glyphs of a page from line0, column0 to line1,
    column1 of file, consecutive ones on a line merged. *)
val range_rects :
  t -> glyph array -> Jstr.t -> int -> int -> int -> int -> (Jstr.t -> Brr.Tarray.uint8 option) -> rect list
