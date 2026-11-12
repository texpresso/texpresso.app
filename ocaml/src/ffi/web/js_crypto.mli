(** The random values and digests of the browser (crypto). *)

val random_uuid : unit -> Jstr.t option
(** [crypto.randomUUID()], None where the browser has none (pages not
    served securely). *)

val random_bytes : int -> Brr.Tarray.uint8
(** [crypto.getRandomValues] of n bytes. *)

val sha256 : Brr.Tarray.uint8 -> Brr.Tarray.Buffer.t Fut.or_error
(** [crypto.subtle.digest("SHA-256", bytes)] (an error where the browser
    has none: pages not served securely). *)
