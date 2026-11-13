(** The files of the bundle, for the engine's worker (worker.ml): its list
    (where each file is), downloads with prefetching (the startup set, the
    packages named in the preambles of the user files, and with each file
    the files it leads TeX to read), their progress told to the page, fonts
    passed to the page as they arrive. *)

type t

val create : Engine_messages.bundle -> t
(** Its list loaded, its prefetch lists (deps) too. *)

val set : t -> Prefetch.list Fut.or_error
(** The list of the bundle, once loaded (TeX starts after it). *)

val prefetch_preambles : t -> (string * Engine_messages.contents) list -> unit
(** User files put: the packages of the documents among them downloaded
    ahead. *)

val fetch : t -> string -> Brr.Tarray.uint8 option Fut.t
(** A file of the bundle TeX reads (None: not there, or not downloaded),
    and ahead the files it leads TeX to read. *)
