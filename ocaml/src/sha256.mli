(** SHA-256, synchronous: for the sync backend of the worker, which cannot
    wait for crypto.subtle while TeX runs (elsewhere crypto.subtle is
    faster). *)

(** The digest of the bytes, as 64 lowercase hex digits. *)
val sha256 : Brr.Tarray.uint8 -> string
