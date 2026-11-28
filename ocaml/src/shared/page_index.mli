(** The tags of a view of the pages (tags.ml), and what they read: the texts
    as the engine read them, the tagged glyphs of the pages; the pages that
    show lines of a file. For the app (app_index.ml) and the view of the
    VS Code extension (vscode_view.ml). *)

type t

val create :
  viewer:(unit -> Render.viewer) ->
  text_of:(Jstr.t -> Brr.Tarray.uint8 option) ->
  clock:Output.t -> files:Output.t -> calls:Output.t -> unit -> t
(** viewer: the pages shown (the glyphs are forgotten when their output
    changes); text_of: the bytes of a file of the project as the engine
    read them; clock, files, calls: the outputs of the engine the tags are
    made of. *)

val set_tags : t -> Tags.t -> unit
(** The tags, once made (without: none, as with an engine without them) *)

val index : t -> Tags.t option
(** The tags, up to date with the outputs; None without the clock *)

val text_of : t -> Jstr.t -> Brr.Tarray.uint8 option

(** {1 The output before a rollback}

    While the preview draws the pages after the new end from the output
    before (Preview.update), their glyphs and their tags are those of
    that output. *)

val keep_earlier : t -> cut:int -> unit
(** [keep_earlier t ~cut]: the engine rolled back, the XDV to offset cut,
    the clock about to: the tags now are kept for the pages of the output
    now after the cut, until the run reaches its end (or ends); one copy of
    the channels up to the cut, by output kept *)

val tags_of : t -> int -> Tags.t option

val earlier_page : t -> int -> bool
(** A page of the output before (see {!tags_of}) *)
(** The tags of a page: those of the output before for its pages the
    output now does not have yet, else {!index} *)

(** {1 The glyphs of the pages}

    For the output shown: those laid out ({!page_glyphs}) or drawn
    ({!drawn_glyphs}), all forgotten when the output changes. *)

val current_glyphs : t -> unit
(** The glyphs forgotten if the output changed *)

val glyphs_now : t -> int -> Tags.glyph array option
(** The glyphs of a page laid out or drawn *)

val has_glyphs : t -> int -> bool

val page_glyphs : t -> int -> Tags.glyph array Fut.t
(** The glyphs of a page, laid out if need be *)

val drawn_glyphs : t -> int -> Xdv.result -> unit
(** The glyphs of a page drawn *)

val pages_showing : t -> Jstr.t -> int -> int -> int list
(** The pages showing lines line0 to line1 of a file (by the tags) *)

val page_at : t -> current:int -> Jstr.t -> int -> int option
(** The page of a line of a file nearest to the page current, or None *)
