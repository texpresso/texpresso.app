(** The view of each text file, so that it opens where it was left: in this
    tab, the exact scroll position (while the text is the same); in the
    project (meta.views, kept across reloads), its first line on screen and
    its cursor. Opening a file, and the preview of files that are not text.
    Sets the hook open_file of App. *)

val save_view : unit -> unit
(** The view of the file open saved *)

val open_file : Jstr.t option -> int option -> int option -> unit
(** [open_file path line column] (a line or column 0 is none; column in
    bytes from 1, as the engine has it) *)

val setup : unit -> unit
