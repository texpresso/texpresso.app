(** IndexedDB, what a store of byte arrays under keys needs: a database
    and its stores, ranges of keys, reading all those of a range, putting
    and deleting. The calls that throw (a store not there, a key not
    valid) raise Js_error.Error. *)

type db
type store

(** A key: a string, or an array of keys (arrays sort after strings). *)
type key = Str of string | Arr of key list

val open_ : string -> int -> stores:string list -> db Fut.or_error
(** [indexedDB.open(name, version)], creating the stores when it upgrades
    the database; an error if it throws or fails. *)

val store : db -> string -> [ `Readonly | `Readwrite ] -> store
(** [db.transaction(name, mode).objectStore(name)]: the store in a
    transaction of its own. *)

type range
(** An IDBKeyRange. *)

val upper_bound : key -> open_:bool -> range
val lower_bound : key -> open_:bool -> range
val bound : key -> key -> lower_open:bool -> upper_open:bool -> range

val delete : store -> range -> unit
(** [store.delete(range)] (its result not awaited). *)

val get_all_keys : store -> range -> key array Fut.or_error
val get_all : store -> range -> Brr.Tarray.uint8 array Fut.or_error
(** The values of a range, in the order of their keys (values that are
    byte arrays). *)

val put : store -> Brr.Tarray.uint8 -> key -> unit
(** [store.put(value, key)] (its result not awaited). *)
