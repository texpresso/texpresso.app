(** The pages of the document, in a scrolling container (the preview pane,
    app_preview.ml).

    Every page has a placeholder of its size, so the layout (and the scroll
    position) is stable across compilations. Only the pages near the
    viewport have a canvas: they are drawn when they become visible, or
    when their content changes, and dropped when they are far away. Links
    of the drawn pages are followed on click with on_link action. Zoom by
    set_zoom, pinch and Ctrl + wheel.

    The viewer is render.ml's, the layouts of the pages drawn and their
    links those of xdv.ml; the overlay (overlay.ml) shows a page drawn from
    other bytes by an override. *)

(** {1 State} *)

(** The pixels of a canvas. *)
type pixels = { pw : float; ph : float; }

(** What a page was drawn with last. *)
type drawn = {
  bytes : Brr.Tarray.uint8;
  drawn_pixels : pixels;
  missing : Pdfobj.ref_key list;
  colors : string option;
}

(** A page: its placeholder, its canvas when near the viewport. *)
type page = {
  el : Brr.El.t;
  mutable canvas : Brr.El.t option;
  mutable size : (float * float) option;  (** width, height in bp *)
  mutable pixels : pixels option;
  mutable drawn : drawn option;
  mutable links : Xdv.link array;
}

(** The colors of dark pages (Color.dark_palette): css → css, and its key. *)
type recolor = (Jstr.t -> Jstr.t) * string

(** A page drawn from other bytes than the output's (the overlay of the
    edits), made on the bytes base of the page in the output: on_drawn
    layout after it is drawn. When the output has another version of the
    page, rebase index layout source gives the override on it, or None:
    the page of the output is shown. *)
type override = {
  index : int;
  obytes : Brr.Tarray.uint8;
  odoc : Xdv.doc;
  page_bytes : Brr.Tarray.uint8;
  base : Brr.Tarray.uint8 option;
  mutable on_drawn : (Xdv.result -> unit) option;
  mutable rebase :
    (int ->
     Xdv.result ->
     Brr.Tarray.uint8 * Xdv.doc -> override option)
    option;
}

type mode = Fit_width | Fit_page | Scale of float

(** A preview (its fields read outside, the mode set with {!set_mode}). *)
type t = private {
  container : Brr.El.t;
  viewer : Render.viewer;
  on_page : int -> int -> unit;
  on_zoom : mode -> float -> unit;
  on_link : Xdv.action option -> unit;
  on_draw : int -> Xdv.result option -> unit;
    (** after a page is drawn: on_draw index layout, the layout drawn if it
        is still that of the output (else None), in the task that drew it *)
  mutable mode : mode;
  mutable scale : float;  (** the zoom resolved *)
  pages : page Dynarray.t;
  mutable bytes : Brr.Tarray.uint8;
  mutable visible : int list;  (** the pages visible, in the order seen *)
  mutable current : int;  (** the page at the top of the viewport *)
  mutable last : float;  (** the last page in the viewport (infinity: the space after the pages too) *)
  mutable rendering : unit Fut.or_error option;
  mutable again : bool;
  mutable single : bool;  (** only the current page is shown *)
  mutable pending : int option;  (** (single) the page shown once drawn *)
  mutable recolor : recolor option;  (** the colors of dark pages, None: as printed *)
  mutable wheel_time : float;
  mutable override : override option;
  mutable mark_index : int option;  (** the page of the mark *)
  mutable hidden : bool;
  mutable scroll_place : (int * float) option;  (** the page at the top, how far down *)
  mutable observer : Observers.t;
  mutable pixel_observer : Observers.t;
  mutable resize_observer : Observers.t;
  mutable observe : unit -> unit;
}

(** [create container viewer ~on_page ~on_zoom ~on_link ~on_draw]: on_page
    current count, the page at the top changed; on_zoom mode scale, the
    zoom changed; on_link action, a link clicked. *)
val create :
  Brr.El.t -> Render.viewer -> on_page:(int -> int -> unit) -> on_zoom:(mode -> float -> unit) ->
  on_link:(Xdv.action option -> unit) -> on_draw:(int -> Xdv.result option -> unit) -> t

(** The pages. *)
val count : t -> int

val laid_out : t -> int -> bool option
(** Whether page i is laid out (its size known: marks go on it), None if
    there is no such page *)

(** {1 Zoom} *)

(** "fit-width", "fit-page" or the scale, as the settings keep it. *)
val set_mode : t -> mode -> unit
(** The mode, for the next layout (nothing redrawn: see {!set_zoom}). *)

val mode_js : mode -> Brr.Json.t

(** The mode of a value of the settings: a mode other than a number,
    fit-width or fit-page is a scale (Number of it). *)
val mode_of : Brr.Json.t -> mode

(** The mode as a text: "fit-width", "fit-page" or the scale. *)
val mode_to_string : mode -> Jstr.t

(** The mode of a text (that of a number: a scale). *)
val mode_of_string : Jstr.t -> mode

(** [set_zoom ?anchor t mode] (scales clamped to 0.1 to 8), keeping the
    place at the top of the viewport, or under the pointer: anchor, its
    client position (x, y). *)
val set_zoom : ?anchor:float * float -> t -> mode -> unit

(** The next zoom step up (direction > 0) or down. *)
val zoom_step : t -> float -> unit

(** {1 Pages} *)

(** Scroll to a page (from 0), or show it (single). *)
val goto : t -> int -> unit

(** One page at a time (slides), or all of them. *)
val set_single : t -> bool -> unit

(** [update ?changed_from t bytes]: the XDV changed: lay out the pages,
    then draw the visible ones. changed_from (None: unknown) is the first
    offset that changed since the last update. *)
val update : ?changed_from:int -> t -> Brr.Tarray.uint8 -> unit Fut.or_error

(** Drop the pages the output no longer has (the document is complete). *)
val trim : t -> unit

(** Redraw everything (e.g. a user file used by the document changed). *)
val invalidate : t -> unit Fut.or_error

(** [set_override t override]: a page drawn from other bytes (overlay.ml),
    or none; the drawing scheduled, None when nothing changed. *)
val set_override : t -> override option -> unit Fut.or_error option

(** The colors of the pages (see Color.dark_palette), drawn again with
    them; None when they are the same. *)
val set_colors : t -> recolor option -> unit Fut.or_error option

(** {1 Places} *)

(** [point_at t client_x client_y]: the page under a client position, and
    the point there in bp. *)
val point_at : t -> float -> float -> (int * float * float) option

(** The link under a client position, among those of the drawn pages. *)
val link_at : t -> float -> float -> Xdv.link option

(** [goto_point t index y]: scroll to a point of a page (a destination),
    near the top; y in bp from the top of the page. *)
val goto_point : t -> int -> float -> unit

(** [highlight t index rects]: show rectangles of a page (in bp),
    scrolling them into view if needed. They fade out after a moment. *)
val highlight : t -> int -> Xdv.rect list -> unit

(** [mark ?scroll ?kind ?focus t index rects]: a lasting mark on
    rectangles of a page (the place of the cursor), or none (index None).
    kind, a class of the mark ("caret": exact, of no width; "selection").
    With scroll, the preview scrolls if it is not on screen: focus, the
    rectangles to show (the caret of a selection), or rects. *)
val mark : ?scroll:bool -> ?kind:string -> ?focus:Xdv.rect list -> t -> int option -> Xdv.rect list -> unit

val moved : t -> unit
(** The container moved to another window (the preview detached or back):
    the observers are made again in that window. *)
