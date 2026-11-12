(** Values of JSON as JavaScript has them (objects, arrays, strings,
    numbers, booleans, null, and undefined for what is missing): for the
    JSON the app passes along or reads loosely (the arguments of a tool
    call, the events of a stream, a request to an API, a map stored), with
    the semantics of JavaScript (truthiness, [String(x)], [===]). *)

type t

(** {1 Constants and constructors} *)

val undefined : t
val null : t
val of_jstr : Jstr.t -> t
val of_string : string -> t
val of_int : int -> t
val of_float : float -> t
val of_bool : bool -> t

val obj : (string * t) list -> t
(** An object, its properties in this order. *)

val obj' : (Jstr.t * t) list -> t
(** An object, its keys set in this order (keys of array indices first, as
    always in JavaScript). *)

val array : t list -> t

(** {1 Tests} *)

val is_none : t -> bool
(** null or undefined *)

val is_undefined : t -> bool
val is_array : t -> bool
val is_string : t -> bool
val is_number : t -> bool

val truthy : t -> bool
(** [!!x] *)

val equal : t -> t -> bool
(** [===] *)

val equal_jstr : t -> Jstr.t -> bool
(** [x === s] *)

(** {1 Reading} *)

val get : t -> string -> t
(** [o.k] (a TypeError on null or undefined). *)

val get' : t -> Jstr.t -> t
(** [o[k]] *)

val field : t -> string -> t
(** [o?.k] *)

val member : t -> Jstr.t -> t option
(** [o[k]], None when null or undefined (keys of the prototype included,
    as in JavaScript). *)

val ( |? ) : t -> t -> t
(** [x ?? d] *)

val string : t -> Jstr.t option
(** The string, if it is one. *)

val as_jstr : t -> Jstr.t
(** The value taken as a string, unchecked (a string in practice; [+]
    would convert anything else). *)

val as_float : t -> float
(** The value taken as a number, unchecked. *)

val as_int : t -> int
(** The value taken as an int, unchecked (an integer in practice). *)

val text : t -> Jstr.t
(** [String(x)] *)

val number : t -> float
(** [Number(x)] *)

val to_int32 : t -> int
(** [x | 0] *)

val to_list : t -> t list
(** The elements of an array. *)

val to_jstr_list : t -> Jstr.t list
(** The strings of an array of strings. *)

val length : t -> int
(** [a.length] of an array. *)

val nth : t -> int -> t
(** [a[i]] of an array. *)

val keys : t -> Jstr.t list
(** [Object.keys(o)] *)

(** {1 Changing} *)

val set : t -> string -> t -> unit
(** [o.k = x] *)

val set' : t -> Jstr.t -> t -> unit
(** [o[k] = x] *)

val delete : t -> Jstr.t -> unit
(** [delete o[k]] *)

val assign : t list -> t
(** [Object.assign({}, ...l)]: a new object. *)

val assign_into : t -> t list -> unit
(** [Object.assign(o, ...l)] *)

val push : t -> t -> unit
(** [a.push(x)] *)

(** {1 Text} *)

val parse : Jstr.t -> t option
(** [JSON.parse(s)], None when it is not JSON. *)

val parse_exn : Jstr.t -> t
(** [JSON.parse(s)]. @raise Js_error.Error when not JSON. *)

val stringify : ?indent:int -> t -> Jstr.t
(** [JSON.stringify(x, null, indent)] *)

val unique_sorted : t list -> t
(** [Array.from(new Set(l)).sort()]: an array without repeats, sorted as
    strings. *)

(** {1 Of Brr} *)

val of_json : Brr.Json.t -> t
(** A value of Brr's JSON (what [Fetch.Body.json] gives, and the values
    the modules not yet typed pass as such). *)

val to_json : t -> Brr.Json.t

(** {1 Views} *)

val live : keys:(unit -> Jstr.t list) -> get:(Jstr.t -> t) -> set:(Jstr.t -> t -> unit) -> t
(** An object whose properties are [keys ()], in this order, read with
    [get] and written with [set] (a Proxy): an OCaml value seen and changed
    as an object of JavaScript (by the console, the tests). *)

(* B2 group 2: bytes among the values *)

val uint8 : t -> Brr.Tarray.uint8 option
(** The value, if a Uint8Array ([x instanceof Uint8Array]). *)
