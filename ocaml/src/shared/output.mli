(** An output of the engine (the DVI, the log, the terminal, the
    diagnostics, the channels of the clock), assembled from offset-tagged
    chunks: an empty chunk truncates (the engine rolled back to that
    position). The outputs shown as text keep what they showed after the
    place the engine rolled back to, from the next line (separator), until
    it reaches the end (finish). *)

(** (read only outside: [version] tells a change) *)
type t = private {
  mutable bytes : Brr.Tarray.uint8;
  mutable length : int;
  mutable changed : float;  (** first offset changed since take_changed (infinity: none) *)
  mutable version : int;    (** incremented by every change *)
  separator : int option;   (** of lines, for outputs that keep what they showed *)
  mutable kept : Brr.Tarray.uint8;
  mutable shared : int;  (** the bytes seen by a snapshot: they stay *)
}

(** An empty output; [separator]: the byte ending the lines (or records)
    of an output shown as text, which keeps them over a rollback. *)
val create : ?separator:int -> unit -> t

(** The bytes written so far (a view, valid until the next write). *)
val data : t -> Brr.Tarray.uint8

(** The bytes written so far, a view that later writes leave unchanged (a
    write over them goes to a new buffer). *)
val snapshot : t -> Brr.Tarray.uint8

(** The bytes written, then the lines kept from before a rollback. *)
val shown : t -> Brr.Tarray.uint8

(** [truncate t offset]: the engine rolled back to offset. *)
val truncate : t -> int -> unit

(** [write t offset chunk]: the bytes of chunk at offset (empty: truncate). *)
val write : t -> int -> Brr.Tarray.uint8 -> unit

(** The engine reached the end: nothing kept from before any more. *)
val finish : t -> unit

(** The first offset changed since the last call (infinity: none). *)
val take_changed : t -> float
