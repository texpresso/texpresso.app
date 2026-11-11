(** A project synced with a remote copy, both ways: a folder on disk
    (folder.ml) or a folder of Dropbox (dropbox.ml), for app_folder.ml.

    A pass compares each file with the version last synced (link.base: path
    → [{ hash, stamp }], kept with the project; stamp: what the remote says
    of its version, that changes with it): a file changed on one side only
    goes to the other, deleted or not. Changed on both: the same contents
    are fine; otherwise, on the first pass, link.prefer ('folder' or
    'project') decides, and after it the remote's version wins and the
    project's is written next to it as NAME.conflict.EXT. Passes run every
    remote.poll_ms while the page is visible, when the remote says it
    changed (remote.watch), when the page gets the focus, and soon after a
    change in the project. A pass removing more than a few files, and most
    of those synced, asks first (a project reset, a folder emptied or moved
    away).

    The link and its base are those stored by Project (objects of
    JavaScript); stamps are compared as JavaScript does (===). Also the
    helpers of futures of results the modules of remotes and storage
    share. *)

(** {1 Futures of results} *)

val guard : (unit -> ('a, Jv.Error.t) result Fut.t) -> ('a, Jv.Error.t) result Fut.t
(** [f ()], an exception of JavaScript it raises as an error. *)

val ( let* ) :
  ('a, Jv.Error.t) result Fut.t -> ('a -> ('b, Jv.Error.t) result Fut.t) -> ('b, Jv.Error.t) result Fut.t
(** The binding of futures of results, the continuation {!guard}ed. *)

val ok : 'a -> ('a, 'b) result Fut.t

val await_js : Jv.Promise.t -> Jv.t Fut.or_error
(** {!Js.await_js}, a synchronous exception as an error. *)

(** {1 Paths} *)

val ignored_dir : Jstr.t -> bool
(** A folder not synced (hidden, node_modules...). *)

val synced_paths : Jstr.t list -> Jstr.t list
(** The paths of a remote that are synced (for the first link): not hidden
    files and folders, nor the outputs of a desktop LaTeX (.aux, .log, the
    PDF next to its source...). *)

val conflict_name : Jstr.t -> Jstr.t
(** NAME.conflict.EXT of NAME.EXT. *)

val same_bytes : Brr.Tarray.uint8 option -> Brr.Tarray.uint8 option -> bool
(** The same contents, or both absent. *)

(** {1 Remotes} *)

(** A file of the remote. *)
type file = {
  stamp : Jv.t;  (** changes with its version (compared with ===) *)
  size : float;
  read : unit -> Brr.Tarray.uint8 Fut.or_error;
}

(** The remote. *)
type remote = {
  name : unit -> Jstr.t;          (** its name ("proj") *)
  where : unit -> Jstr.t;         (** "the folder proj", in sentences *)
  poll_ms : unit -> float;        (** between passes *)
  permitted : bool -> bool Fut.or_error;
  (** Access granted ([prompt]: may ask, from a click). *)
  list : unit -> (Jstr.t * file) list Fut.or_error;
  (** All the files, in the order of the remote. *)
  write : Jstr.t -> Brr.Tarray.uint8 -> Jv.t option -> Jv.t option Fut.or_error;
  (** [write path bytes listed]: the new stamp, or None when the file
      changed there meanwhile ([listed]: [{ stamp }] of the version it
      replaces, if any). *)
  remove : Jstr.t -> Jv.t -> unit Fut.or_error;
  (** [remove path known] ([known]: its base entry; gone already: fine). *)
  failure : Jv.t -> string option;
  (** What an error is: "permission", "gone", or None (other errors). *)
  watch : ((unit -> unit) -> unit) option;
  (** [f ()] when the remote changes. *)
  unwatch : (unit -> unit) option;
}

(** What the page does for the sync. *)
type hooks = {
  before : unit -> unit;                         (** the edits of the editor into the project *)
  apply : (Jstr.t * Brr.Tarray.uint8) list -> unit;
  (** Files changed there, into the project (the open file through the
      editor). *)
  remove_paths : Jstr.t list -> unit;            (** deleted there *)
  confirm : Jstr.t -> bool;                      (** before removing many files *)
  status : string -> Jstr.t -> unit;
  (** [status state text]: state "synced", "syncing", "conflict", "error",
      "permission" (to reconnect, from a click), "stopped". *)
}

(** {1 Syncs} *)

(** A sync (read only outside). *)
type t = private {
  project : Project.t;
  link : Jv.t;  (** [{ base, prefer, ... }] *)
  remote : remote;
  hooks : hooks;
  mutable timer : int option;
  mutable due : float;
  mutable running : bool;
  mutable again : bool;
  mutable stopped : bool;
  mutable on_focus : Jv.t;
  mutable subscribed : bool;
}

val create : Project.t -> Jv.t -> remote -> hooks -> t
(** [create project link remote hooks] (link: see Project.folder), stopped. *)

val start : t -> bool Fut.or_error
(** Start passing, when permitted (false: not, the status "permission"). *)

val stop : t -> unit

val name : t -> Jstr.t
(** The name of the remote. *)

val permitted : ?prompt:bool -> t -> bool Fut.or_error
(** Access granted ([prompt]: may ask, from a click). *)
