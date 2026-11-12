(** The addresses of blobs (blob:...), for downloads and drags. *)

val of_bytes : Brr.Tarray.uint8 -> Jstr.t
(** [URL.createObjectURL(new Blob([bytes]))] *)

val of_blob : Brr.Blob.t -> Jstr.t
(** [URL.createObjectURL(blob)] *)

val revoke : Jstr.t -> unit
(** [URL.revokeObjectURL(url)] *)
