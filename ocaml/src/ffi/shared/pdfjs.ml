type document = Jv.t
type page = Jv.t
type viewport = Jv.t

let dir () = Js.url "vendor/pdfjs/"

let pdfjs = ref None
let pdfjs_module () =
  match !pdfjs with
  | Some m -> m
  | None ->
    let m = Fut.map (Result.map (fun m ->
        Jv.set (Jv.get m "GlobalWorkerOptions") "workerSrc" (Jv.of_string (dir () ^ "pdf.worker.min.mjs"));
        m))
        (Js.await_js (Js.import "vendor/pdfjs/pdf.min.mjs")) in
    pdfjs := Some m;
    m

let get_document bytes =
  Fut.bind (pdfjs_module ()) (function
      | Error e -> Fut.return (Error e)
      | Ok pdfjs ->
        let dir = dir () in
        let task = Jv.call pdfjs "getDocument" [| Jv.obj [|
            "data", Brr.Tarray.to_jv bytes;
            "cMapUrl", Jv.of_string (dir ^ "cmaps/"); "cMapPacked", Jv.true';
            "standardFontDataUrl", Jv.of_string (dir ^ "standard_fonts/");
            "wasmUrl", Jv.of_string (dir ^ "wasm/"); "iccUrl", Jv.of_string (dir ^ "iccs/") |] |] in
        Js.await_js (Jv.get task "promise"))

let num_pages doc = Jv.to_int (Jv.get doc "numPages")

let get_page doc n =
  match Jv.call doc "getPage" [| Jv.of_int n |] with
  | p -> Js.await_js p
  | exception Jv.Error e -> Fut.return (Error e)

let view page = Jv.to_array Jv.to_float (Jv.get page "view")
let rotate page = Jv.to_float (Jv.get page "rotate")

let viewport page ~scale = Jv.call page "getViewport" [| Jv.obj [| "scale", Jv.of_float scale |] |]
let viewport_width v = Jv.to_float (Jv.get v "width")
let viewport_height v = Jv.to_float (Jv.get v "height")

let render page canvas viewport =
  let canvas = Brr_canvas.Canvas.to_jv canvas in
  let task = Jv.call page "render" [| Jv.obj [| "canvas", canvas;
                                                "canvasContext", Jv.call canvas "getContext" [| Jv.of_string "2d" |];
                                                "viewport", viewport |] |] in
  Fut.map (Result.map ignore) (Js.await_js (Jv.get task "promise"))
