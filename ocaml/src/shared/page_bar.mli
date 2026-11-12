(** The bar of the pages: the page shown (its number, which goes to a page
    typed, the previous and next ones) and the zoom (a choice of fits and
    scales, the one of a pinch or of Ctrl + wheel shown as a custom one; −
    and +); and the links of the document. For the app (its bar in
    index.html, app_preview.ml) and the view of the VS Code extension (the
    same, made here). *)

type t = {
  prev : Brr.El.t; next : Brr.El.t; page_input : Brr.El.t; page_count : Brr.El.t;
  zoom : Brr.El.t; zoom_in : Brr.El.t; zoom_out : Brr.El.t;
}

val of_ids : (string -> Brr.El.t) -> t
(** The elements of these ids: prev-page, next-page, page-input,
    page-count, zoom, zoom-in, zoom-out *)

val make : unit -> Brr.El.t list * t
(** The elements of a bar, as those of index.html *)

val attach : (unit -> Preview.t) -> t -> unit
(** Their actions on the preview *)

val show_page : t -> int -> int -> unit
(** [show_page t current count]: the page shown (not while it is typed) *)

val show_zoom : t -> Preview.mode -> float -> unit
(** The zoom chosen, or a custom one *)

val follow_link :
  Preview.t -> open_uri:(Jstr.t -> unit) -> notify:(Jstr.t -> unit) -> Xdv.action option -> unit Fut.t
(** A link of the document (hyperref): a web address opened (open_uri),
    others go to their destination *)
