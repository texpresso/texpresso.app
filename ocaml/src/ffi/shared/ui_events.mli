(** What the preview reads of events that Brr's {!Brr.Ev} does not say:
    the detail of a UIEvent, the touches of a TouchEvent. *)

val detail : 'a Brr.Ev.t -> int
(** [e.detail]: of a click, the number of clicks. *)

val touches : 'a Brr.Ev.t -> (float * float) list
(** The places (clientX, clientY) of the touches of a touch event ([]
    for another event). *)

val changed_touches : 'a Brr.Ev.t -> (float * float) list
(** The places of the touches that changed (changedTouches). *)
