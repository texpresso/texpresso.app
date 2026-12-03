(** A text of the project as the engine read it (UTF-8), read in pieces:
    its bytes near the places looked up, the starts of its lines. For the
    tags (tags.ml) and the outline (outline.ml), which only read a line at a
    time: the text of a file edited is read from the editor's (its tree, in
    the app: App_index.source), not made whole as bytes at each key (30 MB
    for a book).

    Offsets are bytes, lines from 1 (ended by \n). *)

type t = {
  length : int;
  get : int -> int;  (** the byte at an offset (-1 out of the text) *)
  sub : int -> int -> Brr.Tarray.uint8;  (** the bytes [from, to_) *)
  line_start : int -> int;  (** the offset of the start of a line (past the last: length) *)
  line_of : int -> int;  (** the line of an offset *)
}

val of_bytes : Brr.Tarray.uint8 -> t
(** The text of bytes (one by bytes: the starts of its lines counted once,
    as far as asked) *)

val spliced : Brr.Tarray.uint8 -> Brr.Tarray.uint8 -> int -> unit
(** [spliced before now from]: the bytes now are before with bytes from
    offset from on changed (a patch): the starts of their lines before from,
    counted in before, kept for now *)
