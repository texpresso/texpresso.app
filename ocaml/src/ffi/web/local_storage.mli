(** localStorage: what the website keeps in the browser (it can be
    blocked: then nothing is kept, and nothing is read). *)

val storage : unit -> Jv.t
(** [localStorage] (undefined, or throwing, when blocked). *)

val get_item : string -> Jstr.t option
(** [localStorage.getItem(k)]: None when missing or blocked. *)

val set_item : string -> Jstr.t -> unit
(** [localStorage.setItem(k, v)], nothing when blocked. *)

val load : string -> Jv.t -> Jv.t
(** [JSON.parse(localStorage[k]) ?? fallback], the fallback when it fails. *)

val save : string -> Jv.t -> unit
(** [localStorage[k] = JSON.stringify(v)], nothing when it fails. *)


(* B2 group 4: AI assistance *)

val set_item_exn : string -> Jstr.t -> unit
(** [localStorage.setItem(k, v)].
    @raise Js_error.Error when blocked or full. *)

val remove_item_exn : string -> unit
(** [localStorage.removeItem(k)].
    @raise Js_error.Error when blocked. *)
(* B2 group 1: an item removed; read, failing when blocked *)

val remove_item : string -> unit
(** [localStorage.removeItem(k)], nothing when blocked. *)

val get_item_exn : string -> Jstr.t option
(** [localStorage.getItem(k)]. @raise Js_error.Error when blocked. *)
