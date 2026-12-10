(** Projects: switching opens the page again on the other one. The
    projects, the last edited first: open one, rename, duplicate or delete
    it (changing project is rare: a dialog, not the header). Another bundle
    or engine for the project opens the page again too. The records of the
    projects (Project.list) are JSON. *)

val open_project : Jstr.t -> unit
(** The page opened on a project (its id, in the address) *)

val render_projects : unit -> unit
(** The projects in the header and the dialog *)

val on_show : (unit -> unit) ref
(** Run as the dialog opens: the settings of this project (bundle, engine)
    shown at its top. *)

val show : unit -> unit
(** The dialog of the projects *)

val from_dialog : (unit -> unit) -> unit -> unit
(** An action of a menu of the dialog (Synchronize ▾, New project ▾): the
    dialog closes first *)

val ask_join : unit -> unit
(** Join a shared project: its link pasted *)

val use_bundle : Jstr.t -> Jstr.t -> unit Fut.or_error
(** [use_bundle name why]: the page opened again with the project on
    another bundle, saying why *)

val use_engine : Jstr.t -> Jstr.t -> unit Fut.or_error
(** [use_engine name why]: the same with another engine *)

val setup : unit -> unit
