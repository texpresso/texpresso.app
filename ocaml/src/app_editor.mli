(** The edits of the editor and the engine: the texts the worker has, so
    that changes are sent as patches; the edits saved in the project; the
    cursor sent to the engine; what an edit or a move of the cursor starts;
    the changes of the project made outside of the editor. Sets the hooks
    save_edits, flush_edits, send_cursor, sent_whole and send_patches of
    App. *)

val on_edit : Cm.Changes.t -> unit
(** The changes (ChangeSet) of an edit of the text open *)

val on_cursor : bool -> unit
(** The cursor moved; [true]: placed by a click or a drag on the preview,
    which shows it already (the preview does not scroll under the
    pointer) *)

val project_text_version : Jstr.t -> int option
(** The version of the text of a file the engine has, when it is the text
    of the project (sent whole, no patches since) *)

val watch_project : unit -> unit
(** The changes of the project made outside of the editor (uploads,
    renames...) followed *)

val setup : unit -> unit
