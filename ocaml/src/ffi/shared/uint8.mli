(** What Brr.Tarray lacks of the operations of Uint8Array. *)

val index_of : Brr.Tarray.uint8 -> int -> from:int -> int
(** [a.indexOf(byte, from)]: -1 if none. *)

external set : Brr.Tarray.uint8 -> int -> int -> unit = "caml_js_set"
(** [a[i] = byte] (Brr.Tarray.set, as a direct call). *)

val includes : Brr.Tarray.uint8 -> int -> bool
(** [a.includes(byte)] *)

val to_blob : ?type':Jstr.t -> Brr.Tarray.uint8 list -> Brr.Blob.t
(** [new Blob(parts, { type })]: the arrays, one after the other. *)
