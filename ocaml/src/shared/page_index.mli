(** The tags of the pages shown (tags.ml), and what they read: the texts
    as the engine read them, the tagged glyphs of the pages; the pages that
    show lines of a file. For the app (app_index.ml) and the view of the
    VS Code extension (vscode_view.ml).

    The pages shown are those of the output now, then, past its end, those
    of the outputs before the rollbacks still drawn (Render.earlier). Each
    page keeps the view of the clock log (Tags.of_log) that has its
    entries: pages of the output before a rollback keep mapping to the
    texts (../../VERSIONS.md). *)

type t

val create :
  viewer:(unit -> Render.viewer) ->
  text_of:(Jstr.t -> Source_text.t option) ->
  log:Clock_log.t -> ?progress:(unit -> int option) -> unit -> t
(** viewer: the pages shown; text_of: the text of a file of the project as
    the engine read them; log: the clock log of the engine; progress: how
    far the engine read (CHAN_PROGRESS: None after a rollback until it
    says), whether the log has the entries of a page (without: always) *)

val log : t -> Clock_log.t

val index : t -> Tags.t option
(** The view of the log now; None while empty *)

val text_of : t -> Jstr.t -> Source_text.t option

val before_rollback : t -> unit
(** The log is about to be truncated: the pages of the output now keep the
    view of the log until then (O(the pages since the last rollback)) *)

val count : t -> int
(** The pages shown *)

val tags_of : t -> int -> Tags.t option
(** The view of the log of a page shown: the log now for those of the
    output now, else the one the page kept (None: none) *)

val earlier_page : t -> int -> bool
(** A page of an output before a rollback (see {!tags_of}) *)

(** {1 The glyphs of the pages}

    By page: laid out ({!page_glyphs}) or drawn ({!drawn_glyphs}), the same
    page in any output. *)

val glyphs_now : t -> int -> Tags.glyph array option
(** The glyphs of a page laid out or drawn *)

val has_glyphs : t -> int -> bool

val page_glyphs : t -> int -> Tags.glyph array Fut.t
(** The glyphs of a page, laid out if need be *)

val drawn_glyphs : t -> int -> Xdv.result -> unit
(** The glyphs of a page drawn *)

val page : t -> int -> Tags.page option
(** A page with its glyphs (laid out or drawn) and its entries in its view
    ({!tags_of}) *)

(** {1 The pages of a place} *)

val showing : t -> from:int -> Jstr.t -> int -> int -> int Seq.t
(** [showing t ~from path line0 line1]: the pages showing lines line0 to
    line1 of a file (by what their tags read, and the macro calls their
    glyphs were made in), from page from outwards: from, from - 1,
    from + 1... (lazy: what is not taken is not looked at) *)

val pages_showing : t -> Jstr.t -> int -> int -> int list
(** All of them, in order *)

val around : t -> from:int -> Jstr.t -> int -> int -> int list
(** The pages showing lines line0 to line1 next to the one nearest from
    (the slides of a frame) *)

val page_at : t -> current:int -> Jstr.t -> int -> int option
(** The page showing a line nearest to current *)
