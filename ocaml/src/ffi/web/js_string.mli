(** The functions of strings of JavaScript that Js and Jstr do not have. *)

val from_code_point : float -> Jstr.t
(** [String.fromCodePoint(n)]. @raise Js_error.Error (a RangeError) when
    not a code point (NaN...). *)

val from_char_code : float -> Jstr.t
(** [String.fromCharCode(n)]: the UTF-16 unit of n modulo 2¹⁶ (NaN: 0). *)

val replace_all : Jstr.t -> sub:Jstr.t -> by:Jstr.t -> Jstr.t
(** [s.replaceAll(sub, by)] (by with its $ patterns). *)

val locale_compare : Jstr.t -> Jstr.t -> int
(** [a.localeCompare(b)]: the order of the locale. *)

val btoa : Jstr.t -> Jstr.t
(** [btoa(s)]: base64 of a latin-1 string. *)
