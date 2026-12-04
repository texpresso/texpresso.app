(** Rendering XDV pages on a canvas: the viewer of the output of the
    engine, for the preview (preview.ml) and the overlay of the edits.

    The canvas has devicePixelRatio pixels per CSS pixel, or the given size
    in pixels: the size it is displayed at, so that it is not resampled. A
    page drawn again on the same canvas paints only what changed. *)

(** What a canvas was drawn with last. *)
type drawn

(** The fonts, pictures and pages of a document (read only outside). *)
type viewer = private {
  fonts : Fonts.t;
  images : Images.t;
  scanner : Xdv.scanner;
  mutable bytes : Brr.Tarray.uint8;  (** the XDV, possibly incomplete *)
  mutable doc : Xdv.doc;
  mutable partial_redraw : bool;  (** paint only what changed (true) *)
  drawn : (Canvas.canvas, drawn) Weak_map.t;  (** canvas → what it was drawn with *)
  mutable patch : Canvas.canvas option;  (** the canvas of the partial redraws *)
  mutable earlier : Xdv.doc list;
  (** the documents of the outputs before rollbacks (their pages, not their
      bytes: those of the pages they do not share with [doc]), newest
      first, each longer than the newer ones: the pages past [doc] are
      drawn from the newest that has them, the last version of each (see
      Preview.update) *)
}

(** [create load_file]: load_file name, a future of the bytes of a file
    (fonts, pictures) or None. *)
val create : (string -> Brr.Tarray.uint8 option Fut.t) -> viewer

val set_earlier : viewer -> Xdv.doc list -> unit

(** [earlier_source viewer index]: the output a page past [doc] is drawn
    from (see [earlier]), None for a page of [doc] or of none. *)
val earlier_source : viewer -> int -> Xdv.doc option

(** [update ?changed_from viewer bytes]: the XDV now (possibly
    incomplete). changed_from: the offset of the first byte that may
    differ from the previous update (by default, found by comparing
    them). See Xdv.update. *)
val update : ?changed_from:int -> viewer -> Brr.Tarray.uint8 -> unit

(** The pages complete. *)
val page_count : viewer -> int

(** The page (from 0) interpreted, without drawing; of doc (default: the
    output now). *)
val layout : ?doc:Xdv.doc -> viewer -> int -> (Xdv.result, exn) result Fut.t

(** The page of a destination (hyperref), or -1. *)
val dest_page : viewer -> Jstr.t -> int

(** Zoom 1 = 96 dpi; Fit f: the zoom f width, of the page width (in bp),
    e.g. to fit a width. *)
type zoom = Zoom of float | Fit of (float -> float)

(** A page drawn: the page interpreted, damage (the region painted again,
    [x0, y0, x1, y1] in pixels, or None when all was), the objects missing
    when it was drawn. *)
type rendered = { page : Xdv.result; damage : float array option; missing : Pdfobj.ref_key list }

(** [render_page ?zoom ?pixels ?source ?recolor viewer index canvas]: draw
    a page on a canvas, of the given size in pixels (width, height) or at
    zoom. source: a document to draw the page of in place of the output's
    (overlay.ml, the outputs before).
    recolor: the colors of dark pages (Color.dark_palette) with its key,
    None for those of the document. *)
val render_page :
  ?zoom:zoom -> ?pixels:float * float -> ?source:Xdv.doc ->
  ?recolor:(Jstr.t -> Jstr.t) * string -> viewer -> int -> Canvas.canvas -> (rendered, exn) result Fut.t

(** An error of the renderer, for the console. *)
val error_value : exn -> Js_error.t
