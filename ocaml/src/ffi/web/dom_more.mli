(** What the modules of the website do with the DOM that neither Brr nor
    Dom say: dialogs, pointer capture, media queries. *)

val show : Brr.El.t -> unit
(** [dialog.show()]: a dialog shown, not modal. *)

val close : Brr.El.t -> unit
(** [dialog.close()] *)

val is_open : Brr.El.t -> bool
(** [!!dialog.open] *)

val set_pointer_capture : Brr.El.t -> int -> unit
(** [el.setPointerCapture(pointerId)] *)

val focusable : Brr.El.t -> bool
(** The element has a method focus. *)

(** [matchMedia(query)] *)
module Media_query : sig
  type t
  val v : string -> t
  val matches : t -> bool
  val on_change : t -> (unit -> unit) -> unit
  (** [f ()] when it matches or stops matching, for good. *)
end

val element_by_id : ?also:Brr.Document.t -> string -> Brr.El.t
(** [document.getElementById(id)], else in [also]: null when missing, as
    in JavaScript (for the code that tests it as such). *)

val location_hash : unit -> Jstr.t
(** [location.hash] *)

val session_set : string -> Jstr.t -> unit
(** [sessionStorage.setItem(k, v)] (failures ignored) *)

val performance_now : unit -> float
(** [performance.now()] (performance as it is at the call) *)

val reload : unit -> unit
(** [location.reload()] *)

(* B2 groups 4 and 6: dialogs, forms, sharing *)

val confirm : Jstr.t -> bool
(** [confirm(text)]: whether the user said yes. *)

val show_modal : Brr.El.t -> unit
(** [dialog.showModal()] *)

val close_with : Brr.El.t -> Jstr.t -> unit
(** [dialog.close(returnValue)] *)

val return_value : Brr.El.t -> Jstr.t
(** [dialog.returnValue] *)

val set_return_value : Brr.El.t -> Jstr.t -> unit

val submitter : 'a Brr.Ev.t -> Brr.El.t option
(** [e.submitter] of a submit event: the button that submitted the form. *)

val request_submit : Brr.El.t -> unit
(** [form.requestSubmit()] *)

val form_element : Brr.El.t -> string -> Brr.El.t
(** [form.elements[name]] *)

val contains : Brr.El.t -> Brr.El.t -> bool
(** [contains a b]: [a.contains(b)] *)

val client_rects : Brr.El.t -> Dom.rect list
(** [el.getClientRects()]: the boxes of an inline element, line by line. *)

val style_property : Brr.El.t -> Jstr.t -> Jstr.t
(** [el.style.getPropertyValue(name)] (custom properties too, unlike
    Brr's El.inline_style). *)

val exec_copy : unit -> unit
(** [document.execCommand("copy")] *)

val can_share : unit -> bool
(** Whether the system can share ([navigator.share]: phones, installed
    apps). *)

val share : title:Jstr.t -> text:Jstr.t -> url:Jstr.t -> unit
(** [navigator.share({ title, text, url })], its failure (cancelled)
    ignored. *)

val set_handler : Brr.El.t -> string -> (unit -> unit) -> unit
(** [el["on" + type] = f]: the one handler of an event (another replaces
    it). *)

val on_attributes : Brr.El.t -> string list -> (unit -> unit) -> unit
(** [f ()] when these attributes of the element change (a
    MutationObserver), for good. *)

val form_value : Brr.El.t -> string -> Jstr.t
(** [form.elements[name].value]: of a group of radio buttons, the one
    checked ("" when none). *)

val set_form_value : Brr.El.t -> string -> Jstr.t -> unit
(** [form.elements[name].value = v]: of a group of radio buttons, the one
    of this value checked. *)

val alert : Jstr.t -> unit
(** [alert(message)] *)

val prompt : Jstr.t -> Jstr.t -> Jstr.t option
(** [prompt(message, default)]: the text, None when cancelled. *)

(* B2 group 3: the editor *)

val contains_target : Brr.El.t -> Brr.Ev.target option -> bool
(** [el.contains(node)] (false for none). *)

val platform : unit -> Jstr.t
(** [navigator.platform] *)

val css_escape : Jstr.t -> Jstr.t
(** [CSS.escape(s)]: a text as an identifier or a string of a selector. *)

(* B2 group 2: the state of the page, for a crash report *)

val service_worker_controlled : unit -> bool
(** [!!navigator.serviceWorker?.controller]: a service worker controls the
    page. *)
