(** The window of an element: the page's, or another one (the preview
    detached in a window of its own): its devicePixelRatio, its frames, its
    media queries. *)

type t = Brr.Window.t

val global : t
(** The global object (the window of the page). *)

val of_el : Brr.El.t -> t
(** [el.ownerDocument.defaultView], or {!global} when none. *)

val device_pixel_ratio : t -> float
(** 1 when it has none. *)

type frame
val no_frame : frame
(** (cancelled, nothing is) *)

val request_frame : t -> (unit -> unit) -> frame
(** [w.requestAnimationFrame(f)] *)

val cancel_frame : t -> frame -> unit

val on_media_change_once : t -> string -> (unit -> unit) -> unit
(** [w.matchMedia(query).addEventListener("change", f, { once: true })] *)
