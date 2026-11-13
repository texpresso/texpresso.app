(** Offsets in a text (a JavaScript string: UTF-16 units) as UTF-8 bytes
    and as code points. A lone surrogate counts as one code point (as
    [Array.from] has it) and three bytes (U+FFFD). *)

val high : int -> bool
(** A high (leading) surrogate *)

val low : int -> bool
(** A low (trailing) surrogate *)

val code_point_at : Jstr.t -> int -> int
(** [s.codePointAt(i)] *)

val utf8_length : Jstr.t -> int -> int
(** The UTF-8 bytes of the first n units of s *)

val byte_offsets : Jstr.t -> int array
(** The UTF-8 offset of each unit of s, and of its end (the second unit of
    a pair: that of the end of the pair) *)

val units_of_bytes : Jstr.t -> int -> int
(** The units of s before the UTF-8 offset b (a character b is in: with
    it) *)

val code_points : ?stop:int -> Jstr.t -> int
(** The code points of the first stop units of s (default all) *)

val units_of_code_points : Jstr.t -> from:int -> int -> int
(** The units of n code points of s from the unit from (fewer at its end) *)
