(** Numbers as JavaScript reads and writes them, beyond [String(x)]
    (Js.num_str) and [Number(s)] (Js.number); random numbers. *)

val to_fixed : float -> int -> Jstr.t
(** [x.toFixed(digits)]: halves away from zero, on the exact value of x. *)

val to_string : radix:int -> float -> Jstr.t
(** [x.toString(radix)] *)

val parse_float : Jstr.t -> float
(** [parseFloat(s)]: the number at the start of s ("12.5pt": 12.5), NaN if
    none. *)

val random : unit -> float
(** [Math.random()] *)
