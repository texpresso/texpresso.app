(** Engine runs: the outputs of the current run, assembled from
    offset-tagged chunks (an empty chunk truncates: the engine rolled back
    to that position), and the problems and the terminal following them.

    Like the pages, the text outputs (problems, terminal) show what the
    engine wrote up to where it is, then the rest of what they showed
    before it rolled back, from the next line (separator), until the
    engine reaches the end (finish). *)

val render_outputs : unit -> unit
(** The problems and the terminal, from the outputs *)

val schedule_outputs : unit -> unit
(** The same, soon (at most every 250 ms) *)

val finish_outputs : unit -> unit
(** The engine reached the end: what it did not write again forgotten *)
