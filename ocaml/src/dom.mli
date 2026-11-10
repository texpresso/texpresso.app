(** What the modules of the interface do with the DOM that Brr does not
    say in a word: elements with a class and a text, properties, queries,
    inline styles, rectangles, listeners, and the storage of the browser. *)

val jv : Brr.El.t -> Jv.t
(** The element as a value of JavaScript. *)

val el : ?cls:string -> ?text:Jstr.t -> string -> Brr.El.t
(** [document.createElement(tag)], with its class and text (textContent). *)

val set_text : Brr.El.t -> Jstr.t -> unit
(** [el.textContent = t] *)

val set_prop : Brr.El.t -> Jv.prop -> Jv.t -> unit
(** [el[k] = v] *)

val get_prop : Brr.El.t -> Jv.prop -> Jv.t
(** [el[k]] *)

val query : Brr.El.t -> string -> Brr.El.t option
(** [root.querySelector(sel)] *)

val query_all : Brr.El.t -> string -> Brr.El.t list
(** [root.querySelectorAll(sel)], in the order of the document. *)

val closest : Brr.El.t -> string -> Brr.El.t option
(** [el.closest(sel)] *)

val data : Brr.El.t -> Jv.prop -> Jstr.t option
(** [el.dataset[k]] *)

val style : Brr.El.t -> Jv.prop -> string -> unit
(** [el.style[prop] = value] *)

val px : float -> string
(** A length in pixels, as CSS writes it ("12.5px"). *)

(** [getBoundingClientRect()], in CSS pixels of the viewport. *)
type rect = { left : float; top : float; right : float; bottom : float; width : float; height : float }

val rect : Brr.El.t -> rect

val inner_width : unit -> float
(** [window.innerWidth] *)

val inner_height : unit -> float
(** [window.innerHeight] *)

val on : ?opts:Brr.Ev.listen_opts -> Brr.El.t -> 'a Brr.Ev.type' -> ('a Brr.Ev.t -> unit) -> Brr.Ev.listener
(** [el.addEventListener(type, f)]: its key, for Ev.unlisten. *)

val on' : ?opts:Brr.Ev.listen_opts -> Brr.El.t -> 'a Brr.Ev.type' -> ('a Brr.Ev.t -> unit) -> unit
(** {!on}, for good. *)

val target : 'a Brr.Ev.t -> Brr.El.t option
(** The target of an event, as an element (None when it is not one). *)

val storage : unit -> Jv.t
(** [localStorage] (undefined, or throwing, when blocked). *)

val get_item : string -> Jstr.t option
(** [localStorage.getItem(k)]: None when missing or blocked. *)

val set_item : string -> Jstr.t -> unit
(** [localStorage.setItem(k, v)], nothing when blocked. *)

val json : Jv.t
(** [JSON] *)

val load : string -> Jv.t -> Jv.t
(** [JSON.parse(localStorage[k]) ?? fallback], the fallback when it fails. *)

val save : string -> Jv.t -> unit
(** [localStorage[k] = JSON.stringify(v)], nothing when it fails. *)

val submit : Brr.Ev.Type.void Brr.Ev.type'
(** The event "submit" (Brr does not name it). *)
