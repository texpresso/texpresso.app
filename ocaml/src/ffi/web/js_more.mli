(** What the modules need of JavaScript beyond {!Js} and Brr, for the
    storage of the website: the clock and the date, random numbers, the
    order of the locale, errors, Blobs of several parts, the words of an
    Int32Array. *)

(** {1 Time and numbers} *)

val now : unit -> float
(** [Date.now()]: milliseconds since the epoch. *)

(** The date and time of the clock, local. *)
type local_time = { year : int; month : int; (** from 0 *) day : int; hours : int; minutes : int; seconds : int }

val local_time : unit -> local_time
(** Of [new Date()]. *)

val random : unit -> float
(** [Math.random()] *)

val radix : int -> float -> Jstr.t
(** [x.toString(radix)] *)

external int32_get : Brr.Tarray.int32 -> int -> int = "caml_js_get"
(** [a[i]] of an Int32Array (a direct access, for loops). *)

(** {1 Text and bytes} *)

val decode_latin1 : Brr.Tarray.uint8 -> Jstr.t
(** [new TextDecoder("latin1").decode(bytes)] (windows-1252, as browsers
    have it). *)

val has_byte : Brr.Tarray.uint8 -> int -> bool
(** [bytes.includes(b)] *)

val locale_compare : Jstr.t -> Jstr.t -> int
(** [a.localeCompare(b)]: the order of the locale. *)

val btoa : Jstr.t -> Jstr.t
(** [btoa(s)]: base64 of a latin-1 string. *)

(** {1 Errors} *)

val error : string -> Jv.Error.t
(** [new Error(message)] *)

val error_name : Jv.Error.t -> string option
(** Its name (["NotFoundError"]...): None if it has none (or is null, a
    value thrown that is no error). *)

val catch : (unit -> 'a) -> ('a, Jv.Error.t) result
(** [f ()], an exception of JavaScript it raises as an error. *)

val guard : (unit -> ('a, Jv.Error.t) result Fut.t) -> ('a, Jv.Error.t) result Fut.t
(** [f ()], an exception of JavaScript it raises as an error. *)

(** {1 Blobs} *)

val blob : ?type':Jstr.t -> Brr.Tarray.uint8 list -> Brr.Blob.t
(** [new Blob(parts, { type })] *)
