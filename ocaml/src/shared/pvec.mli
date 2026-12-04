(** Persistent vectors of records with large leaves (../../VERSIONS.md):
    a radix tree of 32 children per node whose leaves hold [L.size]
    records, and a last leaf (the tail) written in place. A snapshot is
    O(1) and never changes; the vector goes on (append, truncate) without
    copying what snapshots share, but for a leaf written over below what a
    snapshot of it has (copied first: copy on write).

    The records are the caller's: [slot] gives the leaf and the place of a
    record to write, [find] those of a record to read. *)

module type LEAF = sig
  type t

  val size : int
  (** records by leaf *)

  val create : unit -> t
  val copy : t -> t

  val summary : t -> int -> int
  (** [summary leaf n]: of its first n records (the min of the subtrees
      kept at the nodes: see summary); max_int for none *)
end

module type S = sig
  type leaf

  type t
  (** The vector, going on *)

  type snap
  (** A snapshot *)

  val create : unit -> t
  val length : t -> int

  val snapshot : t -> snap
  val snap_length : snap -> int

  val empty : snap

  val slot : t -> leaf * int
  (** The leaf and the index in it of a record added at the end (written
      by the caller, before the next operation) *)

  val truncate : t -> int -> unit
  (** [truncate t n]: the first n records only *)

  val find : snap -> int -> leaf * int
  (** The leaf of record i (< length) and its index in it: to read only *)

  val find_live : t -> int -> leaf * int

  val set : snap -> int -> (leaf -> int -> unit) -> snap
  (** [set s i write]: another snapshot, the record i (< length) written by
      write on a copy of its leaf (O(log n) and a leaf) *)

  val summary : snap -> int
  (** The min of the summaries of its leaves *)
end

module Make (L : LEAF) : S with type leaf = L.t
