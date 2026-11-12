(** The engine's worker (worker.ml) and the page (app_compile.ml, and the
    view of the VS Code extension): how the worker is started, its
    parameters, the messages it gets, decoded, and those it posts,
    encoded. *)

(** {1 Starting} *)

(** A bundle of config.js, its addresses resolved. *)
type bundle = {
  name : string;
  title : string;  (** (its name if it has none) *)
  files : string;
  list : string;
  deps : string option;
  format : string;
  luatex_format : string option;
  luatex_cache : string option;
}

type bundles
(** The bundles of config.js (a Map, name → bundle). *)

val bundle : bundles -> string option -> bundle option
(** [bundles.get(name)] (None: [get(null)]). *)

val bundle_list : bundles -> bundle list
(** [bundles.values()], in their order. *)

val bundles_of_jv : Jv.t -> bundles
(** The Map of config.js (BUNDLES), for {!Config}. *)

val set_main : (bundles -> string -> unit) -> unit
(** [texpresso_ocaml.worker.main(bundles, default)], which worker.js (or
    the VS Code extension's worker) calls with the bundles of config.js
    and the name of the default one. *)

val param : string -> string option
(** A parameter of the worker: of [texpresso_params] when given (a worker
    made from a blob has no query), of its address otherwise
    ([worker.js?engine=luatex]). *)

(** {1 From the page} *)

type id
(** The id of a run, or of a question, given back with the answers. *)

val no_id : id
(** (null) *)

(** The contents of a file: text, or bytes. *)
type contents = Text of Jstr.t | Bytes of Brr.Tarray.uint8

(** Edits of a text file: (from, to, bytes) replacing byte ranges of the
    current contents, in increasing order. *)
type edit = int * int * Brr.Tarray.uint8

type raw
(** A message as it came. *)

type message =
  | Files of { put : (string * contents) list; remove : string list; version : int option }
      (** [{ cmd: 'files', put: { path: string | Uint8Array }, remove: [path], version }] *)
  | Patch of { path : string; edits : edit list; version : int option }
      (** [{ cmd: 'patch', path, edits, version }] (version: of the texts with it) *)
  | Cursor of { path : string; offset : int }
      (** [{ cmd: 'cursor', path, offset }] (offset in bytes) *)
  | Start of { id : id; name : string; seeds : (string * Brr.Tarray.uint8) list }
      (** [{ cmd: 'start', id, name, seeds: { path: Uint8Array } }] *)
  | Stop
  | View of { page : float; last : float }
      (** [{ cmd: 'view', page, last }]: the page shown, the last in the
          viewport (that page if not given) *)
  | Power of bool  (** [{ cmd: 'power', low }] *)
  | Whole
  | Drawn
  | Query of { qid : id; kind : int; path : string; line : int; column : int; arg : string; flag : int }
      (** [{ cmd: 'query', qid, kind, path, line, column, arg, flag }] (arg
          "" and flag 0 if not given) *)
  | Export of { id : id; xdv : Brr.Tarray.uint8 }
  | Unknown of raw  (** Another command: the message, for the console. *)

val on_message : (message -> unit) -> unit
(** [onmessage] of the worker: f of each message (not of those that are
    not objects). *)

(** {1 To the page} *)

type reply =
  | Ready  (** the engine can start *)
  | Init_failed of Js_error.t  (** [{ cmd: 'error', message, stack }] *)
  | Error of { id : id; error : Js_error.t }  (** [{ cmd: 'error', id, message, stack }] *)
  | Refused of { id : id; message : string }  (** [{ cmd: 'error', id, message }] *)
  | File of { name : string; data : Brr.Tarray.uint8 }  (** a font the engine read, for the pages *)
  | Network of { name : string; detail : string }  (** a file could not be downloaded *)
  | Downloads of { name : string option; count : int }
  | Prefetch of string list  (** files the pages will need *)
  | Done of id
  | Failed of { id : id; message : string option }
  | Paused of { id : id; cycle : int }
  | Unchanged of id
  | Typing of { id : id; page : int }
  | Shown of { id : id; page : int }
  | Idled of { id : id; ms : float }
  | Page of { id : id; page : int }
  | Outputs of { id : id; put : (string * Brr.Tarray.uint8) list; remove : string list; all : bool }
  | Result of { id : id; success : bool; fatal : string option }
  | Answer of { qid : id; fields : Jstr.t list option }
  | Exported of { id : id; pdf : Brr.Tarray.uint8 option; log : Jstr.t }
      (** (the buffer of the PDF transferred) *)
  | Export_failed of { id : id; message : Jstr.t }

val post : reply -> unit
(** [postMessage(reply)] *)
