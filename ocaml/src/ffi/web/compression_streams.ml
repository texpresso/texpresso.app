(* Compression streams *)

open Brr

type format = Deflate_raw | Deflate | Gzip

let name = function Deflate_raw -> "deflate-raw" | Deflate -> "deflate" | Gzip -> "gzip"

(* Bytes through a stream: new Response(new Blob([bytes]).stream().pipeThrough(stream)).arrayBuffer() *)
let squeeze cls format (bytes : Tarray.uint8) : Tarray.uint8 Fut.or_error =
  Js_error.guard (fun () ->
      let stream = Jv.new' (Jv.get Jv.global cls) [| Jv.of_string (name format) |] in
      let blob = Jv.new' (Jv.get Jv.global "Blob") [| Jv.of_list Tarray.to_jv [ bytes ] |] in
      let out = Jv.new' (Jv.get Jv.global "Response") [| Jv.call (Jv.call blob "stream" [||]) "pipeThrough" [| stream |] |] in
      Fut.map (Result.map (fun b -> Tarray.of_buffer Tarray.Uint8 (Tarray.Buffer.of_jv b)))
        (Js.await_js (Jv.call out "arrayBuffer" [||])))

let compress f b = squeeze "CompressionStream" f b
let decompress f b = squeeze "DecompressionStream" f b
