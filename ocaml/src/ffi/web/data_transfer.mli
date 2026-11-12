(** What Brr does not say of the data of a drag (DataTransfer): its types,
    its data set, its files, and the entries of its items (the files and
    folders dropped, File and Directory Entries API). *)

val has_type : Brr.Ev.Data_transfer.t -> Jstr.t -> bool
(** [dt.types.includes(type)] *)

val get_data : Brr.Ev.Data_transfer.t -> Jstr.t -> Jstr.t
(** [dt.getData(type)] ("" if none) *)

val set_data : Brr.Ev.Data_transfer.t -> Jstr.t -> Jstr.t -> unit
(** [dt.setData(type, data)] *)

val files : Brr.Ev.Data_transfer.t -> Brr.File.t list
(** [Array.from(dt.files)] *)

(** A file or folder dropped (FileSystemEntry). *)
module Entry : sig
  type t

  val of_item : Brr.Ev.Data_transfer.Item.t -> t option
  (** [item.webkitGetAsEntry()], None when the browser does not have it or
      the item is no file. *)

  val is_file : t -> bool
  val is_directory : t -> bool
  val name : t -> Jstr.t

  val file : t -> Brr.File.t option Fut.t
  (** The file of a file entry, None when it cannot be read. *)

  val children : t -> t list option Fut.t
  (** The entries of a folder (all the batches of readEntries), None when
      they cannot be read. *)
end
