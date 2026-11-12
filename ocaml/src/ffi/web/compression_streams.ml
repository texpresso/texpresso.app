(* The compression streams of the browser *)

open Brr

type format = Deflate_raw | Deflate | Gzip | Zstd

let name = function Deflate_raw -> "deflate-raw" | Deflate -> "deflate" | Gzip -> "gzip" | Zstd -> "zstd"

(* new Uint8Array(await new Response(stream).arrayBuffer()) *)
let read_stream stream : Tarray.uint8 Fut.or_error =
  let response = Jv.new' (Jv.get Jv.global "Response") [| stream |] in
  Fut.of_promise ~ok:(fun b -> Tarray.of_buffer Tarray.Uint8 (Tarray.Buffer.of_jv b))
    (Jv.call response "arrayBuffer" [||])

let blob_stream (bytes : Tarray.uint8) =
  Jv.call (Jv.new' (Jv.get Jv.global "Blob") [| Jv.of_array Tarray.to_jv [| bytes |] |]) "stream" [||]

(* stream.pipeThrough(new (CompressionStream|DecompressionStream)(format)) *)
let pipe stream cls format =
  Jv.call stream "pipeThrough" [| Jv.new' (Jv.get Jv.global cls) [| Jv.of_string (name format) |] |]

let compression_supported () = not (Jv.is_undefined (Jv.get Jv.global "CompressionStream"))

let decompression_supported format =
  match Jv.new' (Jv.get Jv.global "DecompressionStream") [| Jv.of_string (name format) |] with
  | _ -> true
  | exception Jv.Error _ -> false

let compress format bytes = read_stream (pipe (blob_stream bytes) "CompressionStream" format)
let decompress format bytes = read_stream (pipe (blob_stream bytes) "DecompressionStream" format)
