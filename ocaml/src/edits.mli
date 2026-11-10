(** The edits of the texts sent to the engine, to move the places of the
    clock (tags.ml) read in a text before them to the text now.

    The texts are numbered as they are sent (App.text_version), and the
    engine has the version of those it has (worker.ml, tex_set_version in
    engine/src/rmain.c): each entry of its clock is posted with the version
    its text was read in. The engine reads again what an edit changes, but
    not all of it: the titles of a table of contents read back from the
    .toc before the sections are edited are not read again. A place read in
    version v moves with the edits of its file sent after v; the bytes an
    edit replaced have no place now.

    Offsets are in bytes; those of the clock are only near them on a line
    with characters of several bytes (columns are code points), and move as
    well unless the line is edited between the start of the line and the
    place. *)

type t

(** Infinity of the offsets and versions (max_int). *)
val inf : int

val create : unit -> t

(** [patch t path version ranges]: the text of version, sent as ranges
    (from, to, bytes): bytes from..to of the text sent before replaced, in
    order. *)
val patch : t -> Jstr.t -> int -> (int * int * Brr.Tarray.uint8) list -> unit

(** [whole t path version bytes]: the whole text of version sent (the edit:
    what changed between the bytes kept at both ends). *)
val whole : t -> Jstr.t -> int -> Brr.Tarray.uint8 -> unit

(** [forward ?target t path version offset]: the offset in version target
    (the last by default), or -1 when an edit replaced it. *)
val forward : ?target:int -> t -> Jstr.t -> int -> int -> int

(** [backward ?target t path version offset]: the offset in version of one
    in target: that of the first byte kept from it on. *)
val backward : ?target:int -> t -> Jstr.t -> int -> int -> int

(** [prune t version]: nothing of version or before will be asked. *)
val prune : t -> int -> unit
