(** CompressionStream and DecompressionStream: bytes compressed or
    decompressed by the browser, whole. *)

type format = Deflate_raw  (** RFC 1951, no header *) | Deflate  (** zlib *) | Gzip

val compress : format -> Brr.Tarray.uint8 -> Brr.Tarray.uint8 Fut.or_error
val decompress : format -> Brr.Tarray.uint8 -> Brr.Tarray.uint8 Fut.or_error
(** An error for bytes not in the format. *)
