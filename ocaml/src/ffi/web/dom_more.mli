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

(* B2 group 2: modal dialogs; the state of the page, for a crash report *)

val service_worker_controlled : unit -> bool
(** [!!navigator.serviceWorker?.controller]: a service worker controls the
    page. *)

val show_modal : Brr.El.t -> unit
(** [dialog.showModal()] *)
