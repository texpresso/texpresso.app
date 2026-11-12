(** Functions of the global object of JavaScript that {!Js} does not have:
    parseFloat, typed views of 32-bit words, the conversions of a value of
    JSON (as the settings keep it) by Number and String. *)

val parse_float : Jstr.t -> float
(** [parseFloat(s)]: the number at the start of s ("12.5pt": 12.5), NaN if
    none. *)

(** Int32Arrays over bytes: to compare them four at a time. *)
module Words : sig
  type t

  val of_bytes : Brr.Tarray.uint8 -> int -> t
  (** [of_bytes b n]: the first n words of b, whose byte offset is a
      multiple of 4. *)

  external get : t -> int -> int = "caml_js_get"
  (** The word i (in the range of int: signed). *)
end

(** Values of JSON, as JavaScript converts them. *)
module Value : sig
  val is_number : Brr.Json.t -> bool
  (** [typeof v === "number"] *)

  val to_number : Brr.Json.t -> float
  (** [Number(v)] *)

  val to_jstr : Brr.Json.t -> Jstr.t
  (** [String(v)] *)

  val of_float : float -> Brr.Json.t
  val of_jstr : Jstr.t -> Brr.Json.t
end

external set_byte : Brr.Tarray.uint8 -> int -> int -> unit = "caml_js_set"
(** [a[i] = v] of a Uint8Array (v modulo 256; of a Uint8ClampedArray,
    clamped). (Brr.Tarray.set is deprecated.) *)
