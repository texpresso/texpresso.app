(** What the modules of the website do with the DOM that neither Brr nor
    Dom say: dialogs, pointer capture, media queries. *)

val show : Brr.El.t -> unit
(** [dialog.show()]: a dialog shown, not modal. *)

val close : Brr.El.t -> unit
(** [dialog.close()] *)

val is_open : Brr.El.t -> bool
(** [!!dialog.open] *)

val set_pointer_capture : Brr.El.t -> int -> unit
(** [el.setPointerCapture(pointerId)] *)

val focusable : Brr.El.t -> bool
(** The element has a method focus. *)

(** [matchMedia(query)] *)
module Media_query : sig
  type t
  val v : string -> t
  val matches : t -> bool
  val on_change : t -> (unit -> unit) -> unit
  (** [f ()] when it matches or stops matching, for good. *)
end
