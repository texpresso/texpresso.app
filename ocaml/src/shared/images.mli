(** Pictures included with [\XeTeXpicfile] / [\XeTeXpdffile] (graphicx),
    for the renderer (render.ml) and the previews of image files.

    Each picture has an "image space" in bp, y up, that the renderer places
    on the page (see place_image in render.ml). As in xdvipdfmx:
    - a PDF page covers its crop box, in PDF user space;
    - a raster image covers [0, w] × [0, h], its natural size given by its
      resolution (72 dpi when unspecified).

    PDF pages are drawn by pdf.js (vendor/, loaded when first needed). *)

(** The pictures loaded, and the PDF pages drawn. *)
type t

(** [create load_file]: load_file name, a future of the bytes of a file or
    None. *)
val create : (string -> Brr.Tarray.uint8 option Fut.t) -> t

(** A drawable (ImageBitmap, canvas) covering the rectangle (x, y, width,
    height) of the image space. *)
type drawable = { source : Canvas.image; x : float; y : float; width : float; height : float }

type kind = Raster | Pdf

(** The rectangle covered by a picture in its image space. *)
type box = { kind : kind; bx : float; by : float; bwidth : float; bheight : float }

(** [box t file page]: the rectangle covered by a picture in its image
    space (bp, y up): the crop box of a PDF page (from 1), rotated, or the
    natural size of a raster image. None if the picture cannot be loaded. *)
val box : t -> string -> int -> box option Fut.t

(** [get t file page px_per_bp]: a drawable covering the rectangle of the
    image space; px_per_bp is the wanted resolution, in device pixels per
    bp of image space (PDF pages drawn at the next power of two of it). *)
val get : t -> string -> int -> float -> drawable option Fut.t

(** The file changed: load it again when needed (the document can name it
    with another case). *)
val forget : t -> string -> unit
