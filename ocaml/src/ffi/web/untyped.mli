(** The values of JavaScript that the typed modules and those not typed
    yet pass each other: config.js's exports (config.ml), the links and
    stamps of sync.ml, the shares of collab.ml, the values of the state
    store of the project and its meta for the app's sections. Converted
    here, until those modules are typed (then this module goes). *)

val value : Jv.t -> Idb.value
val jv : Idb.value -> Jv.t

val option : Jv.t -> Idb.value option
(** None for null and undefined. *)

val nullable : Idb.value option -> Jv.t
(** null for None. *)

val nullable_fut : Idb.value option Fut.or_error -> Jv.t Fut.or_error
(** {!nullable} of the value of a future. *)

val string : Jstr.t -> Jv.t
val error : Jv.t -> Jv.Error.t
val dir : Jv.t -> Fs_access.dir

val map_has : Jv.t -> Idb.value -> bool
(** [m.has(k)] of a Map. *)

val json : Idb.value -> Json_value.t
val of_json : Json_value.t -> Idb.value

val meta_string : Yjs.Map.string_value -> Idb.value
(** A value of the meta of a share (bundle, engine), for Project. *)
