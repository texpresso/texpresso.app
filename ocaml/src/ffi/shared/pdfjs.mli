(** pdf.js (vendor/pdfjs/, imported when first needed, its worker set):
    the pages of PDF files, drawn on canvases. *)

(** A PDFDocumentProxy. *)
type document

(** A PDFPageProxy. *)
type page

(** A PageViewport. *)
type viewport

val get_document : Brr.Tarray.uint8 -> document Fut.or_error
(** [getDocument({ data, ... }).promise], with the cmaps, standard fonts,
    wasm and icc files of vendor/pdfjs/. The bytes are transferred to the
    worker of pdf.js (pass a copy). Error: pdf.js could not be loaded, or
    the document not read. *)

val num_pages : document -> int

val get_page : document -> int -> page Fut.or_error
(** [get_page doc n]: the page n (from 1). *)

val view : page -> float array
(** [x0; y0; x1; y1]: the crop box, in PDF user space. *)

val rotate : page -> float
(** In degrees. *)

val viewport : page -> scale:float -> viewport
val viewport_width : viewport -> float
val viewport_height : viewport -> float

val render : page -> Brr_canvas.Canvas.t -> viewport -> unit Fut.or_error
(** Draw the page on the canvas (on its context "2d"), by the viewport. *)
