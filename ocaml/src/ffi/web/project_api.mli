(** The projects as JavaScript sees them: an object per project (the
    tests and the console: window.texpresso.project), the functions on all
    projects the tests use (the class Project), and those of the import
    page (import.html). The app gives the functions; this module makes the
    objects. *)

val bytes_of : Jv.t -> Brr.Tarray.uint8
(** The bytes of a value given as data: a string (UTF-8) or bytes. *)

(** What an object of a project does. *)
type project = {
  id : unit -> Jstr.t;
  name : unit -> Jstr.t;
  share : unit -> Idb.value option;
  bundle : unit -> Jstr.t;
  engine : unit -> Jstr.t;
  files : unit -> Brr.Tarray.uint8 Js_map.t;
  meta : unit -> Idb.value;
  main : unit -> Jstr.t option;
  put : silent:bool -> Jstr.t -> Brr.Tarray.uint8 -> unit;
  put_all : (Jstr.t * Brr.Tarray.uint8) list -> unit;
  remove : Jstr.t -> unit;
  paths : unit -> Jstr.t list;
  folders : unit -> Jstr.t list;
  set_main : silent:bool -> Jstr.t option -> unit;
  set_engine : Jstr.t -> unit Fut.or_error;
  flush : unit -> unit Fut.or_error;
}

val project : project -> Exports.t
(** The object: put(path, data, { silent }), putAll(entries),
    remove(path), paths(), folders(), setMain(path, { silent }),
    setEngine(engine) and flush() (promises), and the getters id, name,
    share, bundle, engine, files, meta, main (null when none). *)

(** The functions on all projects, their values as JavaScript gives them
    (undefined: not given). *)
type projects = {
  list : unit -> Idb.value list Fut.or_error;
  create :
    ?share:Idb.value -> ?bundle:Idb.value -> ?engine:Idb.value -> Idb.value -> (Jstr.t * Idb.value) list ->
    Jstr.t Fut.or_error;
  update : Jstr.t -> Idb.value -> unit Fut.or_error;
}

val projects : projects -> Exports.t
(** The object: list(), create(name, entries, { share, bundle, engine }),
    update(id, fields), each a promise. *)

(** The functions of the import page. *)
type import = {
  bring :
    record:Idb.value -> meta:Idb.value -> files:(Idb.value * Idb.value) list -> state:(Idb.value * Idb.value) list ->
    bool Fut.or_error;
  bring_state : (Idb.value * Idb.value) list -> unit Fut.or_error;
}

val import : import -> Exports.t
(** The object: bring({ record, meta, files, state }) and
    bringState(entries), promises. *)
