(** Problems: the errors and warnings of the run shown (diagnostics.ml), in
    the bottom pane, each opening its place; with the package that defines
    an undefined command (hints.ml), the trace of an error (asked of the
    engine), and a fix asked of AI assistance. *)

val update : unit -> unit
(** The problems of the outputs ({!App.problems}), in the pane: with those
    of a run before that the engine has not passed yet (problem_track.ml) *)

val has_stale : unit -> bool
(** Whether problems of a run before are shown (they go as the engine
    progresses) *)

val finish : unit -> unit
(** The end of a run: the problems of before not emitted again go *)

val citation_fix : (Brr.El.t -> Diagnostics.problem -> unit) ref
(** More of the row of a problem when it is made (app_zotero: Add from
    Zotero) *)
