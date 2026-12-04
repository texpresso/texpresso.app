(** What the modules need of JavaScript that Brr does not give as is: the
    operations of strings, regular expressions, numbers and objects of
    JavaScript, with its semantics (indices in UTF-16 units, NaN,
    truthiness), and tables keyed by its strings. Used everywhere; the
    externals are direct calls (runtime.js), for code that makes many. *)

(** {1 Regular expressions} *)

val re : ?flags:string -> string -> Brr.Regexp.t
(** A regular expression, as the literal [/source/flags]. (Compiled at each
    call: made once, at top level, unless it has the flags g or y.) *)

val group : Brr.Regexp.Result.t -> int -> Jstr.t option
(** The group [i] of a match (0: the whole match), or None when it did not
    participate (undefined). *)

external test : Brr.Regexp.t -> Jstr.t -> bool = "texpresso_re_test"
(** [re.test(s)] *)

val exec : Brr.Regexp.t -> Jstr.t -> Brr.Regexp.Result.t option
(** [re.exec(s)] *)

val replace : Brr.Regexp.t -> by:string -> Jstr.t -> Jstr.t
(** [s.replace(re, by)]: the first match, or all of them for a /g re ([by]
    with its $1... patterns). *)

val split : Brr.Regexp.t -> Jstr.t -> Jstr.t array
(** [s.split(re)] *)

val match_all : Brr.Regexp.t -> Jstr.t -> Brr.Regexp.Result.t array
(** [[...s.matchAll(re)]] (re with the flag g). *)

(** {1 Strings} *)

val decode : Brr.Tarray.uint8 -> Jstr.t
(** [new TextDecoder().decode(bytes)]: UTF-8, invalid bytes replaced. *)

val decode_fatal : Brr.Tarray.uint8 -> Jstr.t option
(** The bytes as UTF-8, or None when they are not. *)

val encode : Jstr.t -> Brr.Tarray.uint8
(** [new TextEncoder().encode(s)] *)

val chars : Jstr.t -> Jstr.t array
(** [Array.from(s)]: the characters (code points) of a string. *)

val char_at : Jstr.t -> int -> Jstr.t
(** [s.charAt(i)]: a UTF-16 unit, as JavaScript indexes strings; "" out of
    the string (Jstr.get_jstr is a code point, and fails out of it). *)

val char_code : Jstr.t -> int -> int
(** [s.charCodeAt(i)], -1 out of the string. *)

val index_of : ?from:int -> Jstr.t -> Jstr.t -> int
(** [s.indexOf(sub, from)]: -1 if none. *)

val last_index_of : ?from:int -> Jstr.t -> Jstr.t -> int
(** [s.lastIndexOf(sub, from)]: -1 if none. *)

val starts_with_at : Jstr.t -> Jstr.t -> int -> bool
(** [s.startsWith(prefix, at)] *)

val latin1 : Brr.Tarray.uint8 -> Jstr.t
(** [String.fromCharCode(...bytes)]: the bytes as a latin-1 string, one
    UTF-16 unit each. *)

external of_bytes : string -> Jstr.t = "caml_jsbytes_of_string"
(** A byte string (latin-1: specials, PDF code) as a string of JavaScript,
    one UTF-16 unit per byte: the same string in js_of_ocaml. *)

external to_bytes : Jstr.t -> string = "caml_string_of_jsbytes"
(** The converse of {!of_bytes} (units above 255 truncated). *)

val uint8_of_bytes : string -> Brr.Tarray.uint8
(** The bytes of a byte string. *)

(** The operations of strings as direct calls, for code that makes many. *)
module Str : sig
  external length : Jstr.t -> int = "texpresso_str_length"
  (** In UTF-16 units. *)

  external equal : Jstr.t -> Jstr.t -> bool = "texpresso_str_equal"
  (** [===] (Jstr.equal is the polymorphic [=], slow). *)

  external slice : Jstr.t -> int -> int -> Jstr.t = "texpresso_str_slice"
  (** [s.slice(start, stop)] *)

  external slice_from : Jstr.t -> int -> Jstr.t = "texpresso_str_slice_from"
  (** [s.slice(start)] *)

  external char_at : Jstr.t -> int -> Jstr.t = "texpresso_str_char_at"
  (** [s[i]], "" out of it. *)

  external code_at : Jstr.t -> int -> int = "texpresso_str_code_at"
  (** [s.charCodeAt(i)], -1 out of it. *)

  external index_of : Jstr.t -> Jstr.t -> int -> int = "texpresso_str_index_of"
  (** [s.indexOf(sub, from)], -1 if none. *)

  external lower : Jstr.t -> Jstr.t = "texpresso_str_lower"
  external upper : Jstr.t -> Jstr.t = "texpresso_str_upper"
  external base : Jstr.t -> Jstr.t = "texpresso_str_base"
  (** [s] without its accents: decomposed (NFD), the combining marks taken out. *)

  external append : Jstr.t -> Jstr.t -> Jstr.t = "texpresso_str_append"

  val compare : Jstr.t -> Jstr.t -> int
  (** The order of [<] on strings (UTF-16 units: [Array.prototype.sort]) *)
end

(** Tables keyed by strings of JavaScript: Maps (whose strings keep their
    hash, and which iterate in the order of insertion), with the functions
    of Hashtbl the app uses. *)
module Tbl : sig
  type 'a t
  val create : int -> 'a t
  (** (the size is ignored) *)

  val find_opt : 'a t -> Jstr.t -> 'a option
  val find : 'a t -> Jstr.t -> 'a
  (** @raise Not_found *)

  val mem : 'a t -> Jstr.t -> bool
  val replace : 'a t -> Jstr.t -> 'a -> unit
  val remove : 'a t -> Jstr.t -> unit
  val length : 'a t -> int
  val reset : 'a t -> unit
  val iter : (Jstr.t -> 'a -> unit) -> 'a t -> unit
  (** In the order of insertion, over a copy (the table may change). *)

  val fold : (Jstr.t -> 'a -> 'b -> 'b) -> 'a t -> 'b -> 'b
end

(** Tables keyed by ints, hashed cheaply. *)
module Ints : Hashtbl.S with type key = int

(** Tables keyed by strings of OCaml. *)
module Strings : Hashtbl.S with type key = string

(** {1 Numbers} *)

val int_of : Jstr.t -> int
(** [Number(s)], for strings of digits (0 when not one). *)

val number : Jstr.t -> float
(** [Number(s)]: NaN when not a number, 0 for blanks. *)

val parse_int : ?radix:int -> Jstr.t -> float
(** [parseInt(s, radix)] (radix 10 by default): NaN if none. *)

val num_str : float -> string
(** [String(x)], as templates print a number. *)

val round : float -> float
(** [Math.round(x)]: halves up. *)

val to_integer : float -> float
(** ToIntegerOrInfinity, for the indices of JavaScript: NaN 0, truncated. *)

external to_int32 : Jv.t -> int = "texpresso_int32"
(** [x | 0] (ToInt32). *)

(** {1 Values and objects} *)

val truthy : Jv.t -> bool
(** [!!v], the truthiness of JavaScript (Jv.to_bool is not). *)

external less : Jv.t -> Jv.t -> bool = "texpresso_less"
(** [a < b] of JavaScript, for any two values. *)

val nullable : ('a -> Jv.t) -> 'a option -> Jv.t
(** null, or the value. *)

val byte : Brr.Tarray.uint8 -> int -> int
(** [a[i]] of a Uint8Array (undefined out of it, as in JavaScript). *)

type ints = Brr.Tarray.int32
(** An Int32Array, of ints (32 bits in JavaScript) *)

val ints : int -> ints
(** new Int32Array(n) *)

val ints_get : ints -> int -> int
val ints_set : ints -> int -> int -> unit
val ints_copy : ints -> ints

val slice : ?start:int -> ?stop:int -> 'a array -> 'a array
(** [a.slice(start, stop)] of an array: negative indices from the end. *)

val merge : Jv.t -> Jv.t -> Jv.t
(** [{ ...a, ...b }] *)

val getter : Jv.t -> string -> (unit -> 'a) -> unit
(** [Object.defineProperty(o, name, { get })] *)

val property : Jv.t -> string -> get:(unit -> 'a) -> set:('b -> 'c) -> unit
(** [Object.defineProperty(o, name, { get, set })] *)

(** {1 Modules and promises} *)

val import : string -> Jv.Promise.t
(** [import(path)], path relative to the root of the app: a promise of the
    module. *)

external import' : Jv.t -> Jv.t = "texpresso_import"
(** {!import} of a path given as a value of JavaScript. *)

val url : string -> string
(** The address of path, relative to the root of the app. *)

val await_js : Jv.Promise.t -> Jv.t Fut.or_error
(** A future of a promise: its value, or its rejection. *)
