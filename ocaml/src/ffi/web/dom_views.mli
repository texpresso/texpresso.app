(** What the views of the page (the preview, in a window of its own or
    not, the layout, the slides, the files that are not text) do with the
    DOM that neither Brr nor Dom and Dom_more say: windows opened, nodes
    cloned and put back in place, attributes observed, key events copied,
    fullscreen, scrolling, object URLs, persistent storage. *)

(** {1 Windows} (opened with [Brr.Window.open']) *)

val window_document : Brr.Window.t -> Brr.Document.t
(** [w.document] *)

val focus_window : Brr.Window.t -> unit
(** [w.focus()]: the window brought to the front. *)

val scroll_to : float -> float -> unit
(** [window.scrollTo(x, y)] *)

(** {1 Nodes} *)

val clone : Brr.El.t -> Brr.El.t
(** [el.cloneNode(true)]: a deep copy. *)

val contains : Brr.El.t -> Brr.El.t -> bool
(** [el.contains(other)] *)

type place
(** The place of a node: its parent and its next sibling (a node of any
    kind, or none). *)

val place : Brr.El.t -> place
(** [el.parentNode], [el.nextSibling] *)

val put_back : place -> Brr.El.t -> unit
(** [parent.insertBefore(el, next)]: the element at that place. *)

val scroll_into_view : block:string -> Brr.El.t -> unit
(** [el.scrollIntoView({ block })] ("start", "center", "end", "nearest") *)

(** {1 Observers} *)

type observer

val no_observer : observer

val observe_attributes : Brr.El.t -> (unit -> unit) -> observer
(** A MutationObserver of the attributes of an element: [f ()] when they
    change. *)

val disconnect : observer -> unit
(** Nothing of {!no_observer}. *)

(** {1 Events} *)

val redispatch_key : Brr.Ev.Keyboard.t Brr.Ev.t -> Brr.Document.t -> bool
(** A copy of a key event (its key, code, modifiers, repeat), bubbling,
    dispatched to the document: whether its default was prevented. *)

val request_fullscreen : Brr.El.t -> (unit -> unit) -> unit
(** [el.requestFullscreen()], where the browser has it, then [f ()] once
    in fullscreen (a refusal ignored). *)

(** {1 Object URLs} *)

type object_url

val no_object_url : object_url

val object_url : Brr.Tarray.uint8 -> type_:string -> object_url
(** [URL.createObjectURL(new Blob([bytes], { type }))] *)

val revoke_object_url : object_url -> unit
(** Nothing of {!no_object_url}. *)

val url : object_url -> Jstr.t

(** {1 Storage} *)

val persist_storage : unit -> unit
(** [navigator.storage.persist()], where the browser has it: the storage
    of the site kept even when the device is short of space. *)
