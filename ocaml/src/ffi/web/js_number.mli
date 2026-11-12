(** Numbers as JavaScript writes them, beyond [String(x)] (Js.num_str). *)

val to_fixed : float -> int -> Jstr.t
(** [x.toFixed(digits)]: halves away from zero, on the exact value of x. *)
