(** On-screen keyboards: the VirtualKeyboard API (Chrome), else the
    visual viewport (Safari, where the keyboard shrinks it). *)

val virtual_keyboard : (float -> unit) -> bool
(** Where [navigator.virtualKeyboard] is: the keyboard set to overlay the
    content ([overlaysContent = true]), [f height] at each change of its
    geometry (its boundingRect); whether it is there. *)

(** [window.visualViewport] *)
module Visual : sig
  type t
  val get : unit -> t option
  val height : t -> float
  val offset_top : t -> float
  val on_resize : t -> (unit -> unit) -> unit
end
