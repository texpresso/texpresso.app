(** Paths of the files of a project: relative, with "/" between their
    parts. *)

val split : Jstr.t -> Jstr.t list
val join : Jstr.t list -> Jstr.t

val basename : Jstr.t -> Jstr.t
(** The last part *)

val dirname : Jstr.t -> Jstr.t
(** All but the last part ("" at the top) *)

val dirs : Jstr.t -> Jstr.t list
(** The parts but the last *)

val in_dir : Jstr.t -> Jstr.t -> bool
(** [in_dir dir path]: path is under dir ("" holds everything) *)

val in_folder : Jstr.t -> Jstr.t -> Jstr.t
(** [in_folder dir name]: dir/name (name at the top if dir is "") *)

val extension : Jstr.t -> Jstr.t
(** In lower case, "" if none *)

val stem : ?ext:Jstr.t -> Jstr.t -> Jstr.t
(** The last part without its extension ext (default .tex), if it has it *)

val trim_slashes : Jstr.t -> Jstr.t
(** Without "/" at its start and end *)

val normalize : Jstr.t -> Jstr.t option
(** A relative path without "." or ".." parts ("\\" as "/"), or None (empty,
    or ".." in it) *)
