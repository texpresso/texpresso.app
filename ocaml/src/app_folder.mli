(** A folder on disk (Chrome, Edge, Opera on desktop: see folder.ml) or of
    Dropbox (dropbox.ml), synced both ways while the project is open
    (sync.ml), as {!App.folder_sync}; its link is JSON stored by Project.
    Also: the dialog asking what the files of a folder or of a repository
    (app_github.ml) replace or join, the first time. *)

val unavailable : string
(** Why the sync with a folder on disk is unavailable (this browser) *)

val hooks : Sync.hooks
(** What a sync does to the project (the GitHub link too) *)

val start_folder : Idb.value -> unit Fut.or_error
(** The sync of a link (a folder handle or Dropbox), the one before
    stopped; the first time, the files joined as the user chooses *)

val ask_folder : ?kind:string -> Jstr.t -> int -> int -> bool -> string option Fut.t
(** [ask_folder ~kind name there here has_document]: the dialog of a first
    link ("folder" by default, or "github") to [name], with [there] files,
    a document among them or not, the project [here] files: the choice
    ("replace", "folder" or "project"), None if cancelled *)

val link_folder : unit -> unit
(** Sync with a folder of this device, chosen (the button, the menu). *)

val link_dropbox : unit -> unit
(** Sync with a folder of Dropbox, chosen. *)

val setup : unit -> unit
