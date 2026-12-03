(** What the view of the pages (page_select.ml, page_bar.ml) uses of the
    DOM, typed: the events of the pointer, of the keys and of the
    clipboard, frames, the documents of the page and of a window of its own
    (the preview detached). *)

(** {1 Events} *)

type target
(** An element, a document or a window *)

val of_el : Brr.El.t -> target
val window : target

type event

val on : ?passive:bool -> ?capture:bool -> target -> string -> (event -> unit) -> unit
(** A listener of the events of this name *)

val prevent_default : event -> unit
val stop_propagation : event -> unit
val default_prevented : event -> bool

val client : event -> float * float
(** The place of a pointer, mouse or touch event, in the viewport *)

val button : event -> int
val buttons : event -> int
(** The buttons pressed (1: the primary one) *)

val on_scrollbar : Brr.El.t -> event -> bool
(** Whether the event may be on the scroll bars of the element: past its
    client area, or on the element itself, not on what it holds (overlay
    scroll bars, over its content, take no room) *)

val detail : event -> int
(** The number of clicks (mousedown) *)

type kind = Mouse | Pen | Touch
val kind : event -> kind

type pointer
val pointer : event -> pointer
val same_pointer : pointer -> pointer -> bool
val capture : Brr.El.t -> pointer -> unit

type modifiers = { shift : bool; ctrl : bool; alt : bool; meta : bool }
val modifiers : event -> modifiers

val key : event -> string

val touches : event -> (float * float) list
(** The places of the touches of a touch event *)

val clipboard_text : event -> Jstr.t
val set_clipboard_text : event -> Jstr.t -> unit

(** {1 Frames, timers} *)

type frame
val no_frame : frame
val request_frame : (unit -> unit) -> frame
val cancel_frame : frame -> unit

type timer
val set_timeout : int -> (unit -> unit) -> timer
val clear_timeout : timer -> unit

(** {1 The place} *)

val is_mac : bool
val coarse_pointer : unit -> bool
(** A touch screen *)

val vibrate : int -> unit

(** {1 A popup in the document of an event} *)

val size : Brr.El.t -> float * float
(** offsetWidth, offsetHeight *)

val place_popup : Brr.El.t -> event -> float -> float -> unit
(** [place_popup el e x y]: el, a popup, moved into the document of the
    target of e if need be (the window of the preview detached), at x, y
    kept in that window *)

val on_press_outside : Brr.El.t -> (unit -> unit) -> unit
(** Called on a press outside the element, in the documents it was placed
    in *)

val focus : ?prevent_scroll:bool -> Brr.El.t -> unit
val is_focused : Brr.El.t -> bool
