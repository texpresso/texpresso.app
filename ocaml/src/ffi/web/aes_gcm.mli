(** The parameters of AES-GCM for Brr_webcrypto's encrypt and decrypt,
    with an IV only (those of Brr say additionalData: undefined, which
    Chromium refuses: "Not a BufferSource"). *)

val params : iv:Brr.Tarray.uint8 -> Brr_webcrypto.Crypto_algo.t
(** [{ name: 'AES-GCM', iv }] *)
