(** The projects, kept in IndexedDB so that they survive reloads: their
    records, files and meta, and the state store (the current project, the
    accounts, the syncs and outputs of the projects). The page has one open
    (App.the_project); its sections change its files through here and
    listen to the changes ({!on_change}).

    Stores: projects (id → [{ id, name, created, modified, share, bundle,
    engine }]), files ([[id, path]] → bytes), meta (id → [{ main, open, ...
    }]), state (key → value: "current" → id...). What IndexedDB keeps is
    JavaScript ({!Idb.value}): the records, the meta of a project (its
    fields are those of the page), the values of the state store.

    The database is that of the newest version of the app open: when a tab
    of a newer version opens it, this one is replaced ({!on_replaced}). *)

(** {1 Files} *)

val extension : Jstr.t -> Jstr.t
(** The extension of a path, in lower case ("" if none). *)

val is_text : Jstr.t -> Brr.Tarray.uint8 option -> bool
(** Whether a file is text (edited; others are only previewed): by its
    extension, else its contents (UTF-8, no NUL, 1 MB at most; empty data
    counts as text, None not). *)

val decode_text : Brr.Tarray.uint8 -> Jstr.t
(** The text of a file: UTF-8, else latin-1. *)

val normalize_path : Jstr.t -> Jstr.t option
(** A relative path without "." or ".." components ("\\" as "/"), or None
    (".." components, nothing left). *)

(** {1 Projects} *)

(** What changed in a project: the paths put (new or changed), those
    removed, whether the main file changed. *)
type change = { put : Jstr.t list; remove : Jstr.t list; main_changed : bool }

val change : ?put:Jstr.t list -> ?remove:Jstr.t list -> ?main_changed:bool -> unit -> change

(** {2 The meta}

    The state of the page kept with a project (its fields, in the order
    they came: the console and the tests read it as such). *)

(** The zoom of the preview: fit-width, fit-page (names), or a scale. *)
type zoom = Zoom_name of Jstr.t | Zoom_scale of float

(** The place of the editor in a file: the line at the top, the cursor. *)
type view = { top : int; head : int }

type meta = private {
  mutable main : Jstr.t option;                  (** the main file (null: None) *)
  mutable open_ : Jstr.t option;                 (** the file open *)
  mutable folders : Jstr.t list option;          (** the empty folders *)
  mutable zoom : zoom option;
  mutable slides : bool option;                  (** slides shown or not (None: by the document) *)
  mutable views : (Jstr.t * view) list option;   (** path → its place *)
  mutable hidden : (Jstr.t * bool) list option;  (** path → hidden or shown in the files pane *)
  mutable hide_aux : bool option;                (** the auxiliary files hidden *)
  mutable other : (Jstr.t * Idb.value) list;     (** the fields not known (or of another type), as they are *)
  mutable keys : Jstr.t list;                    (** the names of the fields, in their order *)
}

(** A field of the meta, set. *)
type meta_field =
  | Open of Jstr.t option
  | Folders of Jstr.t list
  | Zoom of zoom
  | Slides of bool
  | Views of (Jstr.t * view) list
  | Hidden of (Jstr.t * bool) list
  | Hide_aux of bool

val encode_meta : meta -> Idb.value
(** The meta as JavaScript, as IndexedDB keeps it ([{ main, open, ... }]). *)

(** An open project (read only outside: changed through the functions
    below). *)
type t = private {
  mutable db : Idb.db option;        (** None: nothing is saved *)
  id : Jstr.t;
  mutable name : Jstr.t;
  mutable share : Idb.value option;  (** [{ room, key }] if shared (see collab.ml) *)
  mutable bundle : Jstr.t;           (** the name of its bundle (BUNDLES of config.js) *)
  mutable engine : Jstr.t;           (** its engine (ENGINES of config.js) *)
  mutable record : Idb.value;
  files : Brr.Tarray.uint8 Js_map.t; (** path → bytes, in the order they came *)
  mutable meta : meta;
  listeners : (change -> unit) Dynarray.t;
  unsaved : Brr.Tarray.uint8 option Js.Tbl.t;
  mutable meta_unsaved : bool;
  mutable save_timer : int;
}

val open_ : Jstr.t option -> t Fut.or_error
(** The project with this id, else the one used last, else a new one: it
    becomes the current one. Without IndexedDB, a project that is not
    saved. *)

val file : t -> Jstr.t -> Brr.Tarray.uint8 option
val has : t -> Jstr.t -> bool

val size : t -> int
(** The number of files. *)

val keys : t -> Jstr.t list
(** The paths, in the order they came. *)

val entries : t -> (Jstr.t * Brr.Tarray.uint8) list
(** The files, in the order they came. *)

val paths : t -> Jstr.t list
(** The paths, sorted (localeCompare). *)

val tex_files : t -> Jstr.t list
(** The .tex files, sorted. *)

val main : t -> Jstr.t option
(** The file to compile. *)

val meta_path : t -> string -> Jstr.t option
(** A field of the meta naming a file (main, open). *)

val guess_main : t -> Jstr.t option
(** The .tex file with \documentclass, preferring main.tex; else the first
    .tex file. *)

val folders : t -> Jstr.t list
(** The empty folders made in the files pane: kept until a file goes in
    (the files alone say which folders exist). *)

(** {1 Changes}

    Each notifies the listeners, unless [silent], and is saved soon (in
    batches). *)

val on_change : t -> (change -> unit) -> unit
(** Call [f] with each change. *)

val notify : t -> change -> unit
(** Call the listeners (those added meanwhile too). *)

val put_file : ?silent:bool -> t -> Jstr.t -> Brr.Tarray.uint8 -> unit
(** A new or changed file (the first .tex file becomes the main one). *)

val put_text : ?silent:bool -> t -> Jstr.t -> Jstr.t -> unit
(** {!put_file} of a text, in UTF-8. *)

val put_all : t -> (Jstr.t * Brr.Tarray.uint8) list -> unit
(** Several files at once (uploads): one change. *)

val remove : t -> Jstr.t -> unit
(** (another main file guessed if it was the main one) *)

val remove_all : t -> Jstr.t list -> unit
(** Several files at once (a folder): one change. *)

val rename : t -> Jstr.t -> Jstr.t -> unit
(** [rename t from to_] (the main and open files follow). *)

val rename_all : t -> (Jstr.t * Jstr.t) list -> unit
(** Several renames at once (a folder moved), as (from, to): one change. *)

val set_main : ?silent:bool -> t -> Jstr.t option -> unit

val set_meta : t -> meta_field list -> unit
(** Fields of the meta, set in this order ([Object.assign]). *)

val set_folders : t -> Jstr.t list -> unit
(** The empty folders (see {!folders}). *)

val clear : t -> unit Fut.or_error
(** Remove all the files, and the meta. *)

val flush : ?retry:bool -> t -> unit Fut.or_error
(** Write the pending changes: determined once written. The transaction
    starts at once when it can (flush runs as the page is hidden, maybe
    closed); [retry] (default): on a new connection, if the browser closed
    it. *)

val discard : t -> unit
(** Forget the pending changes and save nothing more (the project is
    deleted). *)

val set_name : t -> Jstr.t -> unit Fut.or_error

val set_share : t -> Idb.value option -> unit Fut.or_error
(** Shared as [{ room, key }], or no more (None). *)

val set_bundle : t -> Jstr.t -> unit Fut.or_error
val set_engine : t -> Jstr.t -> unit Fut.or_error

(** {1 All the projects} *)

val list : unit -> Idb.value list Fut.or_error
(** The records of the projects. *)

val create :
  ?share:Idb.value -> ?bundle:Jstr.t -> ?engine:Jstr.t -> Jstr.t -> (Jstr.t * Idb.value) list -> Jstr.t Fut.or_error
(** [create name entries]: a new project, with files given as (path,
    bytes): its id. The bundle and engine of config.js by default. *)

val copy : Jstr.t -> Jstr.t -> Jstr.t option Fut.or_error
(** [copy id name]: a copy of the project (its files and settings, not its
    sharing nor its syncs): the id of the copy (None without IndexedDB, or
    when there is no such project). *)

val set_name_of : Jstr.t -> Jstr.t -> unit Fut.or_error
(** [set_name_of id name], of a project not open. *)

val delete_project : Jstr.t -> unit Fut.or_error
(** The project of this id, with its entries of the state store. *)

val bundle_name : Jstr.t option -> Jstr.t
(** The bundle of a record: recorded under a former name, or none (the
    projects made before bundles had names). *)

val engine_name : Jstr.t option -> Jstr.t
(** The engine of a record: XeLaTeX (DEFAULT_ENGINE) for those made before
    there was a choice, and for an engine this version does not know. *)

(** {1 The state store} *)

val state : string -> Idb.value option Fut.or_error
(** The value of a key, if any. *)

val set_state : string -> Idb.value option -> unit Fut.or_error
(** None, or a falsy value, deletes the key. *)

val folder : Jstr.t -> Idb.value option Fut.or_error
(** What the project of this id is synced with (sync.ml): a folder on disk
    [{ handle, base, prefer }] (folder.ml), or a folder of Dropbox
    [{ kind: 'dropbox', path, base, prefer }] (dropbox.ml); if any. *)

val set_folder : Jstr.t -> Idb.value option -> unit Fut.or_error

val outputs : Jstr.t -> Idb.value option Fut.or_error
(** Files written by TeX kept across sessions (the outputs pane):
    [{ keep: { path: bool }, files: { path: bytes } }], if any. *)

val set_outputs : Jstr.t -> Idb.value option -> unit Fut.or_error

(** Those files: path → kept or not (as chosen; else by extension), path
    → bytes kept, path → the bytes of the project's file they were written
    over (TeX's version newer than it). *)
type kept = { keep : bool Js_map.t; files : Brr.Tarray.uint8 Js_map.t; over : Brr.Tarray.uint8 Js_map.t }

val kept : Jstr.t -> kept Fut.or_error
(** {!outputs}, decoded (empty when none). *)

val set_kept : Jstr.t -> kept -> unit Fut.or_error

val encode_kept : kept -> Idb.value
(** As the state store keeps it ([{ keep, files, over }]; for the
    console too) *)

(** {1 Other versions of the app} *)

val on_replaced : (unit -> unit) -> unit
(** [f ()] once a tab of a newer version opened the database: this tab may
    save its edits (a transaction started at once still completes), then
    nothing is opened again (it could recreate a deleted database). *)

val on_blocked : (unit -> unit) -> unit
(** [f ()] when opening waits for the tabs of a former version, that do not
    close. *)

(** {1 For JavaScript (project_js.ml)} *)

val create_raw :
  ?share:Idb.value -> ?bundle:Idb.value -> ?engine:Idb.value -> Idb.value -> (Jstr.t * Idb.value) list ->
  Jstr.t Fut.or_error
(** {!create}, its values as JavaScript gives them (undefined: the
    default). *)

val update : Jstr.t -> Idb.value -> unit Fut.or_error
(** [update id fields]: fields of the record of a project, set. *)

val bring :
  record:Idb.value -> meta:Idb.value -> files:(Idb.value * Idb.value) list -> state:(Idb.value * Idb.value) list ->
  bool Fut.or_error
(** A project brought from the app at its former address (import.html): its
    record, meta, files (path, bytes) and entries of the state store (key,
    value). Not when a project of its id is here already: false. *)

val bring_state : (Idb.value * Idb.value) list -> unit Fut.or_error
(** Entries of the state store brought along: those not set here. *)
