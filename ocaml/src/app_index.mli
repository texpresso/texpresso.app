(** The tags of the output (tags.ml) and what they read: the texts as the
    engine read them, the tagged glyphs of the pages; the pages that show
    lines of a file. Shared by the sections of the preview, the outline,
    the slides, the problems. *)

(** {1 Helpers} *)

val strict : Jv.t -> Jv.t -> bool
(** [===] *)

val raf : (unit -> unit) -> Jv.t
(** [requestAnimationFrame] *)

val caf : Jv.t -> unit
(** [cancelAnimationFrame] *)

val num : Jv.t -> float

(** {1 The tags} *)

val index : Page_index.t
(** The tags and the glyphs of the preview *)

val tag_index : unit -> Tags.t option
(** The tags, up to date with the outputs; None without the clock or
    before they are made (app_tags.ml) *)

val text_of : Jstr.t -> Brr.Tarray.uint8 option
(** The bytes of a file of the project as the engine read them (the text
    last sent) *)

(** {1 The glyphs of the pages} (see page_index.mli) *)

val current_glyphs : unit -> unit
val page_glyphs : int -> Tags.glyph array Fut.t
val drawn_glyphs : int -> Xdv.result -> unit

val pages_showing : Jstr.t -> int -> int -> int list
(** The pages showing lines line0 to line1 of a file (by the tags) *)

val preview_at : Jstr.t -> int -> int option
(** The page of a line of a file nearest to the page shown *)
