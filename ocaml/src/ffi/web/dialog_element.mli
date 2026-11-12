(** The dialogs of the page (HTMLDialogElement), and the fields of their
    forms (form.elements). (Shown not modal, closed, open: Dom_more.) *)

val show_modal : Brr.El.t -> unit
(** [dialog.showModal()] *)

val close_with : Brr.El.t -> Jstr.t -> unit
(** [dialog.close(returnValue)] *)

val return_value : Brr.El.t -> Jstr.t
(** [dialog.returnValue] *)

val set_return_value : Brr.El.t -> Jstr.t -> unit
(** [dialog.returnValue = v] *)

val field : Brr.El.t -> string -> Brr.El.t
(** [form.elements[name]], a field of the form (an input). *)

val value : Brr.El.t -> string -> Jstr.t
(** [form.elements[name].value]: of a group of radio buttons, the one
    checked ("" when none). *)

val set_value : Brr.El.t -> string -> Jstr.t -> unit
(** [form.elements[name].value = v]: of a group of radio buttons, the one
    of this value checked. *)

val set_handler : Brr.El.t -> string -> (unit -> unit) -> unit
(** [el["on" + type] = f]: the one listener of that property (another
    replaces it), unlike Ev.listen. *)
