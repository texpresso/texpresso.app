(** Tags (tags.ml): with the retcon engine, the exact places of the glyphs,
    for the caret and the selection in the preview, and the character under
    a click, the pages of a line. The engines without them have none of
    this. Here too: the selection made from the preview, editing from the
    preview (its keys and menu), the place of the cursor in the preview.
    Sets the hook show_in_preview of App. *)

val go_to_source : int * float * float -> unit
(** The source of a point of the preview (page, x, y in bp), opened *)

val platform : string
(** "mac", "win" or "linux" *)

val mod_ : string
(** The modifier key shown in menus: "⌘" or "Ctrl+" *)

val editable : unit -> bool
(** Whether a file is open in the editor, shown *)

val run_key : string list -> bool
(** The commands the editor binds to these keys run, as if typed (whether
    one ran) *)

val type_key : Brr.Ev.Keyboard.t -> bool
(** A key typed in the preview window, typed in the editor: the command
    the editor binds to it, or a character inserted. False for the keys
    that move in the preview (arrows, pages, Home, End), and those not
    typed. *)

val selected_text : unit -> Jstr.t
(** The text selected in the editor *)

val edit : string -> unit -> unit
(** The action of {!editing} of this name (Not_found if none) *)

val show_in_preview : unit -> bool
(** The line of the cursor shown in the preview (whether it could be) *)

val cursor_moved : unit -> unit
(** The cursor moved or the text changed: the preview keeps the place of
    the cursor on screen, scrolled to it at the next mark *)

val opening_from_preview : unit -> bool
(** A file being opened for a click or a drag on the preview: the preview
    does not follow its cursor (the place clicked is on screen) *)

val show_cursor : unit -> bool

(** The file and line (from 1) of the cursor, if a file is open *)
val cursor_line : unit -> (Jstr.t * int) option
(** Whether the place of the cursor is shown in the preview: unless turned
    off, with the tags *)

val mark_cursor : ?scroll:bool -> unit -> unit
(** The place of the cursor in the preview, scrolled to if asked *)

val caret_state : unit -> Jstr.t
(** Why the caret is or is not in the preview, in words *)

val setup : unit -> unit
