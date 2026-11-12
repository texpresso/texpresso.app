(** The compression streams of the browser (CompressionStream,
    DecompressionStream), on bytes: formats "deflate-raw", "deflate",
    "gzip", and "zstd" to decompress in the newer browsers. *)

val compression_supported : unit -> bool
(** Whether the browser compresses (CompressionStream). *)

val decompression_supported : string -> bool
(** Whether the browser decompresses this format ([new
    DecompressionStream(format)] does not raise). *)

val compress : string -> Brr.Tarray.uint8 -> Brr.Tarray.uint8 Fut.or_error
(** The bytes compressed in a format (raises if the browser has not the
    format). *)

val decompress : string -> Brr.Tarray.uint8 -> Brr.Tarray.uint8 Fut.or_error
(** The bytes decompressed from a format (raises if the browser has not
    the format), or the error of the data. *)
