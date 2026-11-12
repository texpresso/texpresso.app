(** The dialogs of the window: alert, confirm, prompt (modal, the page
    waits). *)

val alert : Jstr.t -> unit
(** [alert(message)] *)

val confirm : Jstr.t -> bool
(** [confirm(message)]: whether OK was pressed. *)

val prompt : Jstr.t -> Jstr.t -> Jstr.t option
(** [prompt(message, default)]: the text, None when cancelled. *)
