(** The controls of a form by name ([form[name]]): one control, or the
    radio buttons of a name (a RadioNodeList). *)

type t = Control of Brr.El.t | Radios of Brr.El.t list

val get : Brr.El.t -> string -> t
(** [form[name]] (Not_found when the form has none). *)
