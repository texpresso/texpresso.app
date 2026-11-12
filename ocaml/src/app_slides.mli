(** Slides (beamer): the preview shows one slide at a time, the one of the
    frame being edited. On by default for beamer documents. *)

val slides : bool ref
(** Whether the preview shows slides *)

val follow_pending : bool ref
(** The slide of the cursor is to be shown once it is in the preview *)

val paged : bool ref
(** The slide shown was chosen by the keys since the cursor last moved or
    the text changed, which {!follow} then leaves *)

val slide_of_cursor : unit -> int option
(** The slide of the cursor: the pages of its frame (the current one if it
    is among them: overlays), else the place of its line *)

val follow : unit -> unit
(** The slide of the cursor shown, once it is in the preview *)

val update_frames : unit -> unit
(** The frames of the open file, in the editor bar *)

val update_slides : unit -> unit
(** Slides on or off, for the document (or the project's choice) *)

val slide_page : int -> bool
(** The slide so many before or after the one shown (whether slides are
    on) *)

val slide_key : Brr.Ev.Keyboard.t Brr.Ev.t -> unit
(** The keys of slides (a keydown event) *)

val setup : unit -> unit
