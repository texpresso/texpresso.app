(** Sharing (collab.ml): while this tab edits a shared project, it is
    connected to the other peers, and the editor edits the shared texts
    ({!App.shared}). The authors of the text, the Share dialog, the changes
    kept on the server; and the example a new project starts with. *)

val render_share : unit -> unit
(** The Share button and dialog, for the state of the project *)

val start_shared : ?seed:bool -> unit -> unit Fut.or_error
(** This tab connected to the shared project, editing its document (seed:
    the project's files put in it first, when sharing starts) *)

val start_sharing : unit -> unit Fut.or_error
(** The project shared (from the dialog) *)

val stop_sharing : unit -> unit Fut.or_error
(** The project no longer shared: it stays here as it is; the others keep
    their copy *)

val show_authors : bool ref
(** Who wrote what: the text of the others underlined with their color *)

val example : Jstr.t option ref
(** The text of the example a new project starts with, as seeded *)

val seed : unit -> unit Fut.or_error
(** A new (empty) project given the example document *)

val setup : unit -> unit
