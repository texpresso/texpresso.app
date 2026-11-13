(** Digests of bytes in hexadecimal, kept per array (the same array: not
    computed again). *)

val sha256 : Brr.Tarray.uint8 -> Jstr.t Fut.or_error
(** SHA-256 (the sync of folders compares files by it) *)

val git_blob_sha1 : Brr.Tarray.uint8 -> Jstr.t Fut.or_error
(** The SHA-1 git names the bytes by, as a blob *)
