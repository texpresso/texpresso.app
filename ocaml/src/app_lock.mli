(** One tab at a time edits a project: the others show an overlay, with a
    button to take over. The tab that gives way saves its edits first; a
    tab whose database another one, newer, replaced does too, and asks to
    be reloaded. *)

val held : unit -> bool
(** Whether this tab edits the project *)

val setup : unit -> unit Fut.or_error
(** The lock of the project taken if it is free (else the overlay) *)
