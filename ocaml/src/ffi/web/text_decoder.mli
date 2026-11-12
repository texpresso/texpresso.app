(** TextDecoder, with the encodings it knows (Js.decode: UTF-8). *)

val decode : ?label:Jstr.t -> Brr.Tarray.uint8 -> Jstr.t
(** [new TextDecoder(label).decode(bytes)] (UTF-8 by default), invalid
    bytes replaced. @raise Js_error.Error (a RangeError) when the encoding
    is unknown. *)
