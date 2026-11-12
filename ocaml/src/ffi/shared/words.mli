(** Int32Arrays: the words of bytes, to compare them four at a time, and
    tables of 32-bit words (Brr.Tarray.int32). *)

val of_bytes : Brr.Tarray.uint8 -> int -> Brr.Tarray.int32
(** [of_bytes b n]: the first n words of b (a view), whose byte offset is a
    multiple of 4. *)

external get : Brr.Tarray.int32 -> int -> int = "caml_js_get"
(** [a[i]]: the word i (in the range of int: signed), a direct access for
    loops. *)
