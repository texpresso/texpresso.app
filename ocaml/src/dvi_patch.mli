(** Patches of the operations of a DVI page (overlay.ml): operations as
    lists of bytes, cuts (from, to, bytes) of the page. *)

val set1 : int
val right4 : int

val set_char : int -> int list
(** Set a character (its code) *)

val s32 : int -> int list
(** A signed 32-bit operand, big-endian *)

val right : int -> int list
(** Move right (DVI units) *)

val write_glyphs : int -> int list -> int list -> int list -> int list
(** [write_glyphs width dx dy ids]: an operation of glyphs (XDV 253) *)

val sort_cuts : (int * int * 'a list) list -> (int * int * 'a list) list
(** In the order to apply them: from the end, a removal before an insertion
    at the same offset (it is not removed) *)

val moved : (int * int * 'a list) list -> int -> int
(** The offset after the cuts of a byte not cut *)
