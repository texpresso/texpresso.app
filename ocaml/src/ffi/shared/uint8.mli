(** What Brr.Tarray lacks of the operations of Uint8Array. *)

val index_of : Brr.Tarray.uint8 -> int -> from:int -> int
(** [a.indexOf(byte, from)]: -1 if none. *)

external set : Brr.Tarray.uint8 -> int -> int -> unit = "caml_js_set"
(** [a[i] = byte] (Brr.Tarray.set, as a direct call). *)

val includes : Brr.Tarray.uint8 -> int -> bool
(** [a.includes(byte)] *)

val to_blob : ?type':Jstr.t -> Brr.Tarray.uint8 list -> Brr.Blob.t
(** [new Blob(parts, { type })]: the arrays, one after the other. *)

external get : Brr.Tarray.uint8 -> int -> int = "texpresso_u8_get"
(** [a[i]] (as a direct call) *)

val equal : Brr.Tarray.uint8 -> Brr.Tarray.uint8 -> bool
(** The same bytes. *)

val concat : Brr.Tarray.uint8 list -> Brr.Tarray.uint8
(** The arrays one after the other (the array itself if only one). *)

val hex : Brr.Tarray.uint8 -> string
(** The bytes in hexadecimal, two lowercase digits each. *)

val splice : Brr.Tarray.uint8 -> (int * int * Brr.Tarray.uint8) list -> Brr.Tarray.uint8
(** [splice a edits]: a with each [from, to) replaced by its bytes; the
    edits in order, not overlapping (several insertions at an offset: in
    their order). Invalid_argument if not. *)
