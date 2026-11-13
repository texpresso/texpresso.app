(** The IndexedDB database of the projects: opened once, upgraded from the
    versions before, opened again when the browser closed it (Firefox when
    the page is frozen, Safari in the background, site data cleared...).

    But not when a newer version of the app has it: another tab upgrading
    it (or deleting it) asks this one to close its connection; the database
    of an older version is not opened either. This tab is then replaced:
    nothing is opened again (it could recreate a deleted database). *)

val open_db : unit -> Idb.db option Fut.t
(** The database, None if there is none (no IndexedDB, or replaced). *)

val transaction : ?mode:string -> string list -> Idb.transaction option Fut.or_error
(** A transaction on these stores (mode: "readonly" by default), on a new
    connection if it was closed; None if there is no database. *)

val transaction_or_none : ?mode:string -> string list -> Idb.transaction option Fut.or_error
(** {!transaction}, None on an error. *)

val closed : unit -> 'a Fut.or_error
(** The error of a database closed as it was used. *)

val closing : Js_error.t -> bool
(** Whether an error is that of a closed connection (InvalidStateError). *)

val forget_connection : unit -> unit
(** The connection closed as it was used: opened again at the next use
    (unless replaced). *)

val on_replaced : (unit -> unit) -> unit
(** See {!Project.on_replaced}. *)

val on_blocked : (unit -> unit) -> unit
(** See {!Project.on_blocked}. *)

val new_id : unit -> Jstr.t
(** A new id of a project (a random UUID). *)
