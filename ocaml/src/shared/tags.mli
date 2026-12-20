(** Tags: the places in the sources of the glyphs of the preview, exactly,
    from the input clock of the engine (driver/src/rmain.c): for the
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
    to that of the project, chapter.tex). text_of path gives the text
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

(** A page, its glyphs, and the entries of the log it refers to
    ({!page_entries}). *)
type page = { index : int; glyphs : glyph array; entries : int array }

(** A point of a page (bp): of the glyphs as near a place, the one nearest
    it (where the caret was, or a click). *)
type hint = { page : int; x : float; y : float }

(** The tags of a page of the scanner: runs [first, end) of consecutive
    tags, flat, and the contexts of macro calls. *)
type page_tags = Xdv.page_tags = { runs : int array; contexts : int array }

(** A view of the clock log: a snapshot of it (clock_log.ml), which never
    changes. *)
type t = private {
  entries : Clock_log.Entries.snap;
  calls : Clock_log.Calls.snap;
  n_log : int;  (** the entries *)
  n_calls : int;
  files : Jstr.t array;  (** by serial, resolved *)
  resolve : Jstr.t -> Jstr.t;
  edits : Edits.t option;
  log : Clock_log.t;  (** the log it is a view of *)
  serial : int;  (** that of the log then *)
}

val of_log : Clock_log.t -> t
(** The log as it is: O(1) *)

val oldest : t -> int
(** The oldest version of the texts its entries were read in *)

(** The entry i of the log (of n_log) *)
val entry : t -> int -> entry

(** The call c (of n_calls) *)
val call : t -> int -> call

(** [changed_since t serial]: the first entry of the log and the first
    call changed (written again, or added) since serial (max_int: none),
    in the log of the view. *)
val changed_since : t -> int -> int * int

(** No entry. *)
val empty : t -> bool

(** The entry of the log for a tag (-1: before the first). hint: an entry
    it may be in, or the one before (no search then: the tags of a scan in
    order) *)
val entry_of : ?hint:int -> t -> int -> int

(** The end of the entry i: the clock of the next one, or inf. *)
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
val place_of_glyph : ?shown:(Jstr.t -> bool) -> t -> glyph -> (Jstr.t -> Source_text.t option) -> place option
(** The place of a glyph: of its tag, or of the innermost macro call made in
    the project (text made by the macros of the distribution). With shown,
    a place in a file not shown is skipped for the next one out: the macro
    calls the glyph was made in, innermost first, then the places that read
    its file (\\input); none shown: as without. *)

(** A frame of the stack of a glyph: the glyph itself (its tag), a macro
    call it was made in, a place that read the file of the outermost call
    (\input). file and offset of the tag in the clock (None, -1: unknown);
    at, its place when the file is one of the project. *)
val place_at : Jstr.t -> Source_text.t -> int -> place option
(** [place_at file text offset]: the place of a byte offset in the text of
    file (None: offset < 0) *)

type frame_kind = Glyph | Call | Input
type frame = { kind : frame_kind; tag : int; file : Jstr.t option; offset : int; at : place option }

(** [stack t glyph text_of]: the glyph, its macro calls innermost first,
    then the \input places outwards *)
val stack : t -> glyph -> (Jstr.t -> Source_text.t option) -> frame list

(** The glyph nearest to a point of a page (in bp) *)
val nearest : glyph array -> float -> float -> glyph option

(** [source_at ?caret t glyphs x y text_of]: the source of the glyph of a
    page nearest to a point of it (in bp). With caret, the place of a caret
    there: after the character of the glyph when the point is on its right
    half (a glyph of the text itself, not made by a macro). *)
val source_at :
  ?caret:bool -> ?shown:(Jstr.t -> bool) -> t -> glyph array -> float -> float -> (Jstr.t -> Source_text.t option) ->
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
  ?hint:hint -> t -> page list -> Jstr.t -> int -> int -> (Jstr.t -> Source_text.t option) -> caret option

(** {1 The pages of a place} *)

val page_entries : t -> page_tags -> int array
(** The entries of the log a page refers to, sorted: those of its runs of
    tags, and of the macro calls its glyphs were made in, outwards *)

val union_entries : int array list -> int array

(** What a page shows of the files of the project: by file and version of
    its text, the ranges [lo, hi) of bytes read for its glyphs and the bytes
    of the macro calls they were made in, sorted, merged (flat). *)
type summary = (Jstr.t * int * Js.ints) list

val summarize : t -> page_tags -> (Jstr.t -> bool) -> summary
(** [summarize t page project]: of the files that project accepts *)

val summary_shows : summary -> Jstr.t -> back:(int -> int -> int -> int * int) -> int -> int -> bool
(** [summary_shows s file ~back p0 p1]: whether s has bytes of [p0, p1) of
    file (a point if p0 = p1), offsets in the text now; [back version p0 p1]
    the offsets in the text of a version (inf: gone) *)

(** [range_rects t entries glyphs file line0 column0 line1 column1 text_of]:
    the rectangles of the glyphs of a page (its entries: {!page_entries})
    from line0, column0 to line1, column1 of file, consecutive ones on a
    line merged. *)
val range_rects :
  t -> int array -> glyph array -> Jstr.t -> int -> int -> int -> int -> (Jstr.t -> Source_text.t option) -> rect list
