(** TextDecoder, with the encodings it knows (Js.decode: UTF-8). *)

val decode : ?label:Jstr.t -> Brr.Tarray.uint8 -> Jstr.t
(** [new TextDecoder(label).decode(bytes)] (UTF-8 by default), invalid
    bytes replaced. @raise Js_error.Error (a RangeError) when the encoding
    is unknown. *)

val latin1 : Brr.Tarray.uint8 -> Jstr.t
(** [new TextDecoder("latin1").decode(bytes)]: windows-1252, as browsers
    have it (unlike {!Js.latin1}); one decoder, made once. *)
