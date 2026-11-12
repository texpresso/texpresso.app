(** Editor: one state per text file, keeping undo history and selection;
    the view, its extensions (keys, completion, hints, the review of the
    changes of AI assistance); the files of a shared project edited in
    their Y.Text. Sets the hook state_of of App and {!App.the_editor}. *)

val get_text : unit -> Jstr.t
(** The text open *)

val set_text : Jstr.t -> unit
(** The text open replaced (one change) *)

val setup : unit -> unit
