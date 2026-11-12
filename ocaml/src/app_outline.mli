(** The outline (outline.ml), beside the files: the sectioning commands as
    TeX ran them, from the clock. While the engine runs again after an
    edit, the entries it has not reached yet stay, from its last run (moved
    by the edits), dimmed.

    Also: background analyses waiting for the typing to pause, as the
    engine does before going on past the pages in the viewport. *)

val when_idle : string -> (unit -> unit) -> unit
(** [when_idle key f] runs [f] once the edits have stopped for a moment
    and the engine is not held by them (from its message 'typing' to
    'idled'), at once if so; once for the tasks of a key asked
    meanwhile *)

val set_engine_held : bool -> unit
(** The engine held by the typing, or not (any more) *)

type shown
(** An entry shown *)

val outline_shown : shown list ref
(** The entries shown *)

val shown_json : shown -> Json_value.t
(** An entry shown as JSON (the console API) *)

val mark : unit -> unit
(** The entry the cursor is in marked (the last one before it in its
    file) *)

val update : ?done_:bool -> unit -> unit
(** The outline from the tags, once the typing pauses (done_: the run
    finished) *)

val edited : Jstr.t -> Cm.Changes.t -> Cm.Text.t -> unit
(** [edited path changes before]: the entries in a file edited move with
    its text (the doc before the changes) *)

val show_side : Jstr.t -> unit
(** The side tab shown: "files" or "outline" *)

val setup : unit -> unit
