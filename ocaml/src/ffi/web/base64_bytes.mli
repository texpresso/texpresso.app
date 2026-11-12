(** Bytes in base64 (Brr.Base64 goes through strings). *)

val encode : Brr.Tarray.uint8 -> Jstr.t
(** [bytes.toBase64()] where the browser has it, else [btoa] of the bytes
    as latin-1 (by chunks of 32 KiB). *)
