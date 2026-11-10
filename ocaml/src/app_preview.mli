(** Preview: the viewer of the document (render.ml), whose files are those
    of the project, else of the bundle (downloaded ahead: prefetch.ml), the
    pages in the preview (preview.ml), the overlay of the edits not compiled
    yet (overlay.ml), the downloads shown next to the status mark, the links
    of the document, and the slide window. The viewer, the preview and the
    overlay are App's ({!App.the_viewer}, {!App.the_preview},
    {!App.the_overlay}). *)

val bundle_names : unit -> string array Fut.t
(** The names of the files of the bundle *)

val bundle_files : Prefetch.t
(** Bundle files of the renderer: downloaded ahead when the worker says
    they will be needed *)

val load : string -> Brr.Tarray.uint8 option Fut.t
(** A file of the project (or one whose name differs only by case), else
    of the bundle *)

(** Bundle files downloading: the file waited for, or how many *)
type downloads = { mutable name : string option; mutable count : int }

val worker_downloads : downloads
(** Those of the worker (set from its messages) *)

val show_downloads : unit -> unit
(** The downloads of the worker and of the renderer, next to the status
    mark *)

(** The slide window: the page shown in the preview, drawn to fit a window
    of its own (on a projector, while the editor stays here). Keys move
    between slides as in the preview. *)
module Slide_window : sig
  val is_open : unit -> bool

  val index : unit -> int
  (** The page it shows (-1: none yet) *)

  val updated : unit -> unit
  (** The output changed: the page drawn again if it waited for it *)
end

val page_colors : unit -> unit
(** The colors of the pages, from the theme (dark pages in a dark theme,
    unless turned off) *)

val setup : unit -> unit
