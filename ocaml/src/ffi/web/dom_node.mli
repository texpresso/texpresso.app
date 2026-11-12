(** What Brr does not say of the nodes of the DOM. *)

val contains : Brr.El.t -> Brr.Ev.target option -> bool
(** [el.contains(target)]: whether the target is the element or in it
    (false for none). *)

val css_escape : Jstr.t -> Jstr.t
(** [CSS.escape(s)]: a text as an identifier or a string of a selector. *)
