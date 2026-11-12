(** Addresses of blobs (URL.createObjectURL): a file made by the page,
    downloaded by a link. *)

val create : Brr.Blob.t -> Jstr.t
(** [URL.createObjectURL(blob)] *)

val revoke : Jstr.t -> unit
(** [URL.revokeObjectURL(url)] *)
