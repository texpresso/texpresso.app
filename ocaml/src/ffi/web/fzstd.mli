(** fzstd (vendor/fzstd.mjs): Zstandard decompressed in JavaScript, for
    the browsers that cannot (see {!Compression_streams}). *)

type t
(** The module. *)

val load : unit -> t Fut.or_error
(** [import("vendor/fzstd.mjs")] *)

val decompress : t -> Brr.Tarray.uint8 -> Brr.Tarray.uint8
(** The bytes of a Zstandard frame (raises if they are not one). *)
