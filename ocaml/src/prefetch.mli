(** Downloads of bundle files ahead of their use, shared by the engine's
    worker (worker.ml) and the page (the renderer: app_preview.ml). TeX
    asks for files one at a time, each a round trip: the lists made by
    make-prefetch.py say what else to download at the same time. Also the
    fetches of bundle files, tried again after network failures, and the
    lists of the bundles. *)

type bytes = Brr.Tarray.uint8

(** {1 Prefetchers} *)

(** A prefetcher: its files are kept for its lifetime (later runs use them
    again). *)
type t = {
  download : string -> bool -> bytes option Fut.or_error;
  jobs : int;
  mutable active : int;                         (** background downloads running *)
  queue : string Queue.t;
  queued : (string, unit) Hashtbl.t;
  files : (string, bytes option Fut.t) Hashtbl.t; (** name → future of the contents *)
  done_ : (string, bytes) Hashtbl.t;            (** name → contents, once downloaded *)
  mutable asked : string list;                  (** names asked for and downloading, in order *)
  mutable on_change : (name:string option -> count:int -> unit) option;
  (** Called as the downloads in progress change: their count, and the
      latest name asked for now (None: none). *)
  mutable idlers : (unit -> unit) list;
}

val create : ?jobs:int -> (string -> bool -> bytes option Fut.or_error) -> t
(** [create ~jobs download]: [download name background], a future of the
    contents (None, or an error: missing); [jobs] background downloads at a
    time (8 by default). *)

val want : t -> string list -> unit
(** Download in the background, in order. *)

val get : t -> string -> bytes option Fut.t
(** The contents (None: missing), now (in the foreground). *)

val ready : t -> string -> bytes option
(** The contents, if downloaded already. *)

val put : t -> string -> bytes -> unit
(** Contents obtained elsewhere (synchronous downloads). *)

val idle : t -> unit Fut.t
(** Determined once no background download is left. *)

(** {1 Fetches} *)

val retry_delays : int list
(** The delays (ms) after which failures (an exception, HTTP 0, 429 or 5xx)
    are tried again. *)

val startup_delays : int list
(** Longer ones, for what the engine cannot start without (its list, format
    and wasm), over an unstable connection. *)

val retryable : int -> bool
(** Whether a failure of this HTTP status is tried again. *)

val retry_url : string -> int -> string
(** The address of an attempt (after the first: another address, which no
    cache has). *)

val unhash : bytes -> sha256:(bytes -> string) -> bytes option
(** The contents of a file starting with the sha256 of the rest (hex, on a
    line, see deploy.sh), or None when they do not match. *)

val forget : string -> unit
(** A copy that failed its check: out of the service worker's cache (see
    sw.js). *)

(** A fetch: the contents (None when missing), and why it failed. *)
type fetched = { data : bytes option; detail : string option }

val fetch_retrying : ?hashed:bool -> ?delays:int list -> string -> fetched Fut.t
(** The file at an address, tried again after network failures ([delays],
    {!retry_delays} by default). [hashed]: the file starts with its sha256,
    checked and removed (see {!unhash}), so that a body cut short is not
    taken for the file. *)

(** {1 Bundles} *)

(** The list of a bundle: names, one per line. Deployed, a bundle stores
    once the files it shares with the bundles before it (see deploy.sh): an
    '@folder' line says that the names after it are in that folder of the
    files' address. '#' lines are comments; the first, '# NAME SHA256SUM
    SUFFIX', says how the files are stored: under their name and SUFFIX,
    '~h' for files starting with their sha256 (none: as they are). *)
type list = {
  folders : (string, string) Hashtbl.t;  (** name → address of its folder *)
  names : string array;                  (** in the order of the list *)
  suffix : string;
  hashed : bool;                         (** whether the files start with their sha256 *)
}

val parse_list : string -> string -> (list, string) result
(** [parse_list text files]: the list of its text, the files at the address
    [files]; an error for files stored in a way this app does not read. *)

val load_list : ?delays:int List.t -> list:string -> files:string -> unit -> (list, string) result Fut.t
(** The list of a bundle of config.js: at the address [list], its files at
    [files]. *)

val file_url : list -> string -> string
(** The address of a file of the list. *)

val parse_deps : string -> (string * string List.t) List.t
(** The lists of files to download together: name → files ("*" for the
    startup set), in the order of the text. *)

val preamble_files : Jstr.t -> string List.t
(** The files named by \documentclass and \usepackage in the preamble of a
    LaTeX source ("article.cls", "amsmath.sty"...). *)
