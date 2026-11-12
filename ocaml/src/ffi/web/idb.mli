(** IndexedDB: databases of the browser that keep values of JavaScript
    (their structured clones: objects, strings, numbers, bytes, the
    handles of files...), in stores, by keys (strings, arrays of keys...).
    The values are abstract, read and made by {!Value}. *)

(** {1 Values} *)

type value
(** A value of JavaScript, as IndexedDB keeps it; also its keys. *)

module Value : sig
  type t = value

  val null : t
  val undefined : t
  val is_none : t -> bool
  (** null or undefined *)

  val is_undefined : t -> bool
  val truthy : t -> bool
  (** [!!v] *)

  val equal : t -> t -> bool
  (** [===] *)

  val of_jstr : Jstr.t -> t
  val to_jstr : t -> Jstr.t
  (** A string, as it is. *)

  val text : t -> Jstr.t
  (** [String(v)] *)

  val of_float : float -> t
  val to_float : t -> float
  val of_bool : bool -> t
  val of_bytes : Brr.Tarray.uint8 -> t
  val to_bytes : t -> Brr.Tarray.uint8
  (** A Uint8Array, as it is. *)

  val of_list : t list -> t
  (** An array. *)

  val to_list : t -> t list

  val index : t -> int -> t
  (** [a[i]] of an array (undefined out of it). *)

  val obj : (string * t) array -> t
  (** An object with these fields, in this order. *)

  val get : t -> string -> t
  (** [o[k]] *)

  val set : t -> string -> t -> unit
  (** [o[k] = v] *)

  val delete : t -> string -> unit
  (** [delete o[k]] *)

  val assign : t -> t -> unit
  (** [Object.assign(o, fields)] *)

  val merge : t -> t -> t
  (** [{ ...a, ...b }] *)

  val values : t -> t list
  (** [Object.values(o)] (raises for null and undefined) *)

  val entries : t -> (Jstr.t * t) list
  (** [Object.entries(o)] (raises for null and undefined) *)

  val obj' : (Jstr.t * t) list -> t
  (** An object, its keys set in this order (keys of array indices first,
      as always in JavaScript). *)

  val is_array : t -> bool

  val string : t -> Jstr.t option
  (** The string, if it is one. *)

  val number : t -> float option
  (** The number, if it is one. *)

  val bool : t -> bool option
  (** The boolean, if it is one. *)

  val of_json : Json_value.t -> t
  val to_json : t -> Json_value.t

  (** {2 For the bindings}

      The values as JavaScript has them (in the objects of Project_api,
      Collab_protocol, Sync_link, Fs_access, Console_api). *)

  val of_jv : Jv.t -> t
  val to_jv : t -> Jv.t

  val option_of_jv : Jv.t -> t option
  (** None for null and undefined. *)

  val nullable_to_jv : t option -> Jv.t
  (** null for None. *)
end

(** {1 Requests} *)

type 'a request
(** A request: its result comes once it succeeded. *)

val await : 'a request -> 'a Fut.or_error
(** The result of a request, or its error. *)

val on_success : 'a request -> ('a -> unit) -> unit
(** [f result] once it succeeded (in the transaction, still active). *)

(** {1 Databases} *)

type db
type transaction
type store
type range

val available : unit -> bool
(** Whether the browser has IndexedDB (not in some private modes). *)

val open_ : string -> int -> (db request, Jv.Error.t) result
(** [indexedDB.open(name, version)], or what it raised. *)

val on_upgrade_needed : db request -> (db -> transaction -> int -> unit) -> unit
(** [f db tx old_version] when the database is made or of an older
    version: [tx] makes its stores. *)

val on_blocked : db request -> (unit -> unit) -> unit
(** [f ()] when opening waits for other connections to close. *)

val create_store : db -> string -> store
(** [db.createObjectStore(name)] (keys given with the values). *)

val on_close : db -> (unit -> unit) -> unit
(** [f ()] when the browser closed the connection. *)

val on_version_change : db -> (unit -> unit) -> unit
(** [f ()] when another connection wants a newer version (or to delete
    the database). *)

val close : db -> unit

val transaction : db -> string list -> mode:string -> (transaction, Jv.Error.t) result
(** [db.transaction(stores, mode)] ("readonly", "readwrite"), or what it
    raised (InvalidStateError: the connection is closed). *)

val store : transaction -> string -> store

val complete : transaction -> unit Fut.or_error
(** Determined when the transaction is done: committed, or failed or
    aborted (its error). *)

(** {1 Stores} *)

val bound : value -> value -> range
(** [IDBKeyRange.bound(lower, upper)] *)

val get : store -> value -> value request
(** The value of a key, undefined if none. *)

val get_key : store -> value -> value request
(** The key if there is a value, else undefined. *)

val get_all : ?range:range -> store -> value list request
(** The values, in the order of their keys. *)

val get_all_keys : ?range:range -> store -> value list request

val put : store -> value -> value -> unit
(** [put store value key] *)

val delete : store -> value -> unit
(** The value of a key. *)

val delete_range : store -> range -> unit
