(** The File System Access API (Chrome, Edge and Opera on desktop): the
    folders of the disk the user opened, their files, read and written.
    The asynchronous functions are futures of results, an exception raised
    an error too. *)

val supported : unit -> bool
(** Whether the browser opens folders (showDirectoryPicker). *)

type dir
(** A FileSystemDirectoryHandle: kept in IndexedDB, it is the same folder
    after a reload (its permission asked again). *)

type file_handle
(** A FileSystemFileHandle *)

type handle = Dir of dir | File of file_handle

val of_jv : Jv.t -> dir
val to_jv : dir -> Jv.t

val name : dir -> Jstr.t

(** {1 Listing} *)

type entries
(** An iterator of the entries of a folder. *)

val entries : dir -> entries
val next : entries -> (Jstr.t * handle) option Fut.or_error
(** The next entry, None after the last. *)

(** {1 Permission} *)

val query_permission : dir -> mode:string -> bool Fut.or_error
(** Whether it is granted ("read", "readwrite"). *)

val request_permission : dir -> mode:string -> bool Fut.or_error
(** Asks the user if needed (from a click): granted? *)

(** {1 Entries} *)

val directory : dir -> Jstr.t -> create:bool -> dir Fut.or_error
(** A folder in it, made if [create]. *)

val file_handle : dir -> Jstr.t -> create:bool -> file_handle Fut.or_error
(** A file in it, made (empty) if [create]. *)

val remove_entry : dir -> Jstr.t -> unit Fut.or_error
(** A file in it (NotFoundError if none). *)

(** {1 Files} *)

type file
(** A File read from a handle. *)

val get_file : file_handle -> file Fut.or_error
val last_modified : file -> float
(** In milliseconds since the epoch. *)

val size : file -> float
val bytes : file -> Brr.Tarray.uint8 Fut.or_error

type writable

val create_writable : file_handle -> writable Fut.or_error
val write : writable -> Brr.Tarray.uint8 -> unit Fut.or_error
val close : writable -> unit Fut.or_error
(** The file written, once closed. *)

(* B2 group 1: a folder picked; as IndexedDB keeps it *)

val show_directory_picker : id:string -> mode:string -> dir Fut.or_error
(** [showDirectoryPicker({ id, mode })]: the folder the user picked (an
    AbortError when cancelled). *)

val dir_of_value : Idb.value -> dir
val dir_to_value : dir -> Idb.value
(** A folder handle as IndexedDB keeps it. *)
