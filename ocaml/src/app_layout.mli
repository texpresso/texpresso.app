(** Pane sizes: the file list and the problems in px, the editor as a
    fraction of the space it shares with the preview. Remembered in this
    browser. Small screens (see the CSS): wide, compact (the files in a
    drawer) or single (one pane at a time), from the size of the window.
    The editor and the preview of compact are side by side in landscape,
    one above the other in portrait. Also: the keys of on-screen
    keyboards. *)

(** The layout saved (as JSON: sidebar, split, splitRows, bottom, view,
    panes, filesHidden, side) *)

val panes : unit -> string
(** Its panes: "edit", "both" or "pdf" *)

val files_hidden : unit -> bool
(** Whether the files are folded away (wide) *)

val side_is : string -> bool
(** Whether the side tab shown last is this one ("files", "outline") *)

val set_side : Jstr.t -> unit
(** The side tab shown (saved with {!save_layout}) *)

val save_layout : unit -> unit

val mode : string ref
(** "wide", "compact" or "single", from the size of the window *)

val orient : string ref
(** "cols" (side by side) or "rows" *)

val view : string option ref
(** The pane shown in single mode: "files", "edit", "both" or "pdf" *)

val apply_layout : unit -> unit
(** The layout for the size of the window *)

val set_view : string -> unit
(** The pane shown in single mode (in compact, "files" opens the drawer) *)

val set_panes : string -> unit
(** The panes of the wide layout: "edit", "both" or "pdf" *)

val reveal : string -> unit
(** The editor ("edit") or the preview ("pdf") shown, if hidden *)

val toggle_files : ?show:bool -> unit -> unit
(** The files: folded away or back (wide), the drawer, or their view *)

val set_keyboard : float -> unit
(** The height of an on-screen keyboard (0: none): the page is laid out
    above it, with a bar of the keys TeX needs, which it hides (\ \{ \}
    $...) *)

val setup : unit -> unit
(** The layout set up: the one saved *)

val is_release : unit -> bool
(** The app is the release (edit.texpresso.app), not a test, preprod or
    local one: no details for debugging (the tags of the stack). *)
