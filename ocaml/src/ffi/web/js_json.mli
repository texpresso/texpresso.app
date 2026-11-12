(** Values of JavaScript as JSON makes and reads them, for code that
    builds or walks them as JavaScript does (the order of the keys of its
    objects, its lookups, its sort). *)

type t
(** A value of JavaScript (also undefined). *)

val parse : Jstr.t -> t
(** [JSON.parse(s)]. @raise Js_error.Error when not JSON. *)

val stringify : ?indent:int -> t -> Jstr.t
(** [JSON.stringify(v, null, indent)] *)

val get : t -> string -> t
(** [o.k] (undefined if none). *)

val member : t -> Jstr.t -> t option
(** [o[k]], None when null or undefined (keys of the prototype included,
    as in JavaScript). *)

val to_jstr : t -> Jstr.t
(** A string. *)

val to_jstr_list : t -> Jstr.t list
(** An array of strings. *)

val of_jstr : Jstr.t -> t
val of_list : t list -> t
val null : t
val undefined : t
(** (left out of the objects stringify makes) *)

val obj : (Jstr.t * t) list -> t
(** An object, its keys set in this order (keys of array indices first, as
    always in JavaScript). *)

val unique_sorted : t list -> t
(** [Array.from(new Set(l)).sort()]: an array without repeats, sorted as
    strings. *)
