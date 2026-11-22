(** A GitHub repository the project is committed to and pulled from, on
    demand (github.ml); independent of the sync of app_folder.ml. Its link
    is JSON stored by Project. *)

val github : Github.t option ref
(** The repository, if linked *)

val refresh : ?remote:bool -> unit -> unit Fut.t
(** The status: changes to commit, commits to pull (remote: the branch
    asked again) *)

val start : Brr.Json.t -> unit
(** The repository of a link (as stored: see {!Github.make}) *)

val link_clicked : unit -> unit Fut.or_error
(** Sync with a repository of GitHub (the button, the menu). *)

val ask_dialog : Brr.El.t -> (unit -> 'a Fut.or_error) -> (unit -> unit) -> 'a option Fut.t
(** [ask_dialog dialog check init]: a dialog whose OK runs check (its
    value closes the dialog; an error is shown in it, the dialog stays),
    init run as it opens: the value, or None if cancelled (Zotero too) *)

val setup : unit -> unit
