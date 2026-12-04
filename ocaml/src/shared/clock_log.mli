(** The log of the input clock of the engine (tags.ml), from its channels
    (CHAN_CLOCK, CHAN_FILES, CHAN_CALLS in rmain.c), as persistent vectors
    (pvec.ml): a view of it (Tags.of_log) is a snapshot, O(1), that the
    log going on (appended to, rolled back) never changes. See
    ../../VERSIONS.md. *)

(** The entries: 5 ints each (clock, file, offset, parent, version), 1024
    by leaf; the summary of a leaf, the oldest version of its entries *)
module Entries : Pvec.S with type leaf = Js.ints

(** The macro calls: 2 ints each (parent, tag), 2048 by leaf *)
module Calls : Pvec.S with type leaf = Js.ints

type t

val create : unit -> t

val set_resolve : t -> (Jstr.t -> Jstr.t) -> unit
(** The path of a file of the clock in the project (the name TeX was given:
    [\input{chapter}] is chapter.tex) *)

val set_edits : t -> Edits.t -> unit
(** The edits of the texts sent, by which the places read before move *)

val resolve : t -> Jstr.t -> Jstr.t
val edits : t -> Edits.t option

val write_clock : t -> int -> Brr.Tarray.uint8 -> unit
val write_files : t -> int -> Brr.Tarray.uint8 -> unit
val write_calls : t -> int -> Brr.Tarray.uint8 -> unit
(** [write_* t offset bytes]: a write of the engine on that channel (empty:
    truncated to offset) *)

val reset : t -> unit
(** A new run: empty *)

val entries : t -> Entries.t
val calls : t -> Calls.t
val files : t -> Jstr.t array
(** By serial, resolved; a new array at each change (never changed) *)

val length : t -> int
(** The entries *)

val version : t -> int
(** Changes at each write *)

val serial : t -> int
(** The updates that changed the log or the calls *)

val changed_since : t -> int -> int * int
(** [changed_since t serial]: the first entry of the log and the first call
    changed (written again, or added) since serial (max_int: none) *)
