(** Modal dialogs of the page (<dialog> with a <form method=dialog>): the
    button closing one gives its value. *)

val run : Brr.El.t -> Jstr.t Fut.t
(** Shown (its value reset first), the future of its value once closed:
    that of the button, "" if closed otherwise (Escape) *)

val set_title : Brr.El.t -> Jstr.t -> unit
(** The text of its .dlg-title *)

val set_note : Brr.El.t -> Jstr.t -> unit
(** The text of its .dlg-note *)
