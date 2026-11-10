(** Problems: the errors and warnings of the run shown (diagnostics.ml), in
    the bottom pane, each opening its place; with the package that defines
    an undefined command (hints.ml), the trace of an error (asked of the
    engine), and a fix asked of AI assistance. *)

val problem_js : int * Diagnostics.problem -> Jv.t
(** A problem as JSON, as collectProblems made them (the console API) *)

val update : unit -> unit
(** The problems of the outputs shown ({!App.problems}), in the pane *)
