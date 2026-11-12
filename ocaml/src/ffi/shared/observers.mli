(** IntersectionObserver and ResizeObserver, made in a given window (that
    of the elements they observe). *)

type t
(** An observer, of either kind. *)

val none : t
(** No observer yet (null): {!disconnect} does nothing of it. *)

val intersection :
  Dom_window.t -> root:Brr.El.t -> root_margin:string -> ((Brr.El.t * bool) list -> unit) -> t
(** [intersection w ~root ~root_margin f]: f entries, the elements whose
    intersection with root (grown by root_margin, as in CSS) changed, and
    whether they intersect it now. *)

val resize : Dom_window.t -> ((Brr.El.t * (float * float) option) list -> unit) -> t
(** [resize w f]: f entries, the elements whose size changed, with their
    size in device pixels when observed with {!observe_device_pixels}
    (devicePixelContentBoxSize: inline, block), None otherwise or where
    the browser does not tell. *)

val observe : t -> Brr.El.t -> unit

val observe_device_pixels : t -> Brr.El.t -> unit
(** Observe the size in device pixels (box "device-pixel-content-box") of
    a ResizeObserver: nothing where that box is not supported (Safari). *)

val unobserve : t -> Brr.El.t -> unit

val disconnect : t -> unit
