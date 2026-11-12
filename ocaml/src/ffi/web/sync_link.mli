(** The link of a project synced with a remote copy (sync.ml), as Project
    keeps it (Project.folder): an object of JavaScript, [{ base, prefer,
    kind, ... }], changed in place and stored again whole. Its base: path →
    [{ hash, stamp }], the version last synced of each file (hash: hex
    SHA-256 of the contents; stamp: what the remote says of its version). *)

type t

val of_jv : Jv.t -> t
(** The link, as Project.folder gives it. *)

val value : t -> Idb.value
(** The object, for Project.set_folder. *)

val prefer : t -> Jstr.t option
(** [link.prefer] ("folder" or "project": who wins the first pass). *)

(** An entry of the base (fields not strings: None). *)
type entry = { hash : Jstr.t option; stamp : Jstr.t option }

val paths : t -> Jstr.t list
(** The paths of the base ([Object.keys]). *)

val find : t -> Jstr.t -> entry option
(** The entry of a path, if any (truthy). *)

val set : t -> Jstr.t -> hash:Jstr.t -> stamp:Jstr.t -> unit
(** [base[path] = { hash, stamp }] *)

val remove : t -> Jstr.t -> unit
(** [delete base[path]] *)

(* B2 group 1: the link as Project.folder gives it *)

val of_value : Idb.value -> t
(** The link, as Project.folder gives it. *)
