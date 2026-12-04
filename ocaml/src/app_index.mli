(** The tags of the output (tags.ml) and what they read: the texts as the
    engine read them, the tagged glyphs of the pages; the pages that show
    lines of a file. Shared by the sections of the preview, the outline,
    the slides, the problems. *)

(** {1 The tags} *)

val index : Page_index.t
(** The tags and the glyphs of the preview *)

val tag_index : unit -> Tags.t option
(** The tags, up to date with the outputs; None without the clock or
    before they are made (app_tags.ml) *)

val text_of : Jstr.t -> Brr.Tarray.uint8 option
(** The bytes of a file of the project as the engine read them (the text
    last sent) *)

val source : Jstr.t -> Source_text.t option
(** The text of a file as the engine read it (the text last sent), read in
    pieces: that of the editor by its tree (not made bytes: see text_of) *)

val patched : Jstr.t -> Cm.Text.t -> Cm.Text.t -> (int * int * Brr.Tarray.uint8) list -> unit
(** [patched path before now edits]: the text before of path sent as now
    by a patch (its edits: from, to, bytes): the bytes of now made from
    those of before when asked, not encoded again. *)

(** {1 The glyphs of the pages} (see page_index.mli) *)

val page_glyphs : int -> Tags.glyph array Fut.t
val drawn_glyphs : int -> Xdv.result -> unit

val tags_of : int -> Tags.t option
(** The view of the log of a page (Page_index.tags_of) *)

val page : int -> Tags.page option
(** A page laid out, with its entries (Page_index.page) *)

val pages_showing : Jstr.t -> int -> int -> int list
(** The pages showing lines line0 to line1 of a file (by the tags) *)

val pages_around : Jstr.t -> int -> int -> int list
(** Those next to the one nearest the page shown (the slides of a frame) *)

val preview_at : Jstr.t -> int -> int option
(** The page of a line of a file nearest to the page shown *)
