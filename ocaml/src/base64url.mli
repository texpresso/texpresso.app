(** Base64url (RFC 4648 §5), without padding: room and key names, tokens. *)

val encode : Brr.Tarray.uint8 -> Jstr.t

val decode : Jstr.t -> Brr.Tarray.uint8
(** Raises Js_error.Error if it is not base64url. *)
