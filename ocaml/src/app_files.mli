(** The files pane: the files and folders of the project (folders closed per
    project, in this browser), the hidden ones, the menu of a right-click,
    drag and drop, uploads (archives: where their files go), the project as
    a zip; the choice of the main file. Sets the hook render_files of
    App. *)

val render_main_select : unit -> unit
(** The choice of the main file, from the files *)

val render_files : unit -> unit
(** The files pane *)

val open_dirs_of : Jstr.t -> unit
(** The folders of a path opened (it is shown) *)

val replace_example : bool ref
(** The upload replaces the example of a new project (see the welcome) *)

val add_files : ?into:Jstr.t -> (Jstr.t * Brr.Tarray.uint8) list -> unit Fut.or_error
(** Uploads (path, bytes), from the file input or drag and drop
    (with folders), into a folder ("" by default: the top). For an archive
    at the top, the user chooses where its files go. *)

val archive_project : name:Jstr.t -> Jstr.t -> Brr.Tarray.uint8 -> unit Fut.or_error
(** [archive_project ~name archive bytes]: a new project named [name] of
    the files of an archive (zip, tar, gzip: as {!Zip.archive_kind} tells
    it by the name [archive] and the bytes), opened; an error if it has no
    document. *)

val extract_zip : Jstr.t -> unit Fut.t
(** An archive of the project expanded *)

val project_zip : unit -> Brr.Blob.t Fut.or_error
(** The project as a zip, with the latest edits *)

val is_hidden : Jstr.t -> bool
(** Whether a file is hidden in the files (by the user, or auxiliary). *)

val new_file : unit -> unit
(** A new file, its name asked. *)

val download_project : unit -> unit Fut.or_error
(** The files of the project, as a .zip. *)

val upload : unit -> unit
(** Files of this device added, chosen. *)

val upload_folder : unit -> unit
(** A folder of this device added, chosen. *)

val setup : unit -> unit

val new_folder : unit -> unit
(** Asks the name of a new folder (empty, kept with the project). *)
