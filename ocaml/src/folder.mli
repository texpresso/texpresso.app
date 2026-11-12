(** The folder on disk a project is synced with, both ways (the File System
    Access API: Chrome, Edge and Opera on desktop): a remote of sync.ml, for
    app_folder.ml. A file's stamp is its modification time and size: there
    is no reliable way yet to be told of changes on disk, the folder is
    read every 2 s. *)

val folder_supported : unit -> bool
(** Whether the browser can open folders (showDirectoryPicker). *)

val folder_paths : Fs_access.dir -> Jstr.t list Fut.or_error
(** The paths of the folder that are synced: for the first link. *)

val upgrade_folder_link : Idb.value -> Idb.value
(** The link (of sync.ml, as stored), its entries made before stamps
    ([{ hash, mtime, size }]) given their stamp. *)

val remote : Fs_access.dir -> Sync.remote
(** The folder of a handle, as a remote. *)
