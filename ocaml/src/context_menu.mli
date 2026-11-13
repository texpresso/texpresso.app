(** Context menus (a right click): a hidden element of buttons shown at the
    pointer, kept in the viewport; arrows move between its buttons, Escape,
    a pointer elsewhere or the window left close it. *)

val place : Brr.El.t -> float -> float -> unit
(** Shown at (x, y) of the viewport (moved in if it does not fit), its
    first button focused *)

val attach : Brr.El.t -> close:(unit -> unit) -> unit
(** The keys and the closing of a menu (once, at setup) *)

(** {1 The menu of items} (#file-menu: the files, chat, spelling,
    definitions) *)

val open_ : (string * (unit -> unit)) option list -> float -> float -> unit
(** Items (label, action), None: a separator *)

val setup : unit -> unit
