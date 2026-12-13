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
      (** [{ cmd: 'patch', path, edits, version }] (version: of the texts with
          it), the buffers of the bytes transferred *)
  | Cursor of { path : string; offset : int }
      (** [{ cmd: 'cursor', path, offset }] (offset in bytes) *)
  | Start of { id : id; name : string; seeds : (string * Brr.Tarray.uint8) list }
      (** [{ cmd: 'start', id, name, seeds: { path: Uint8Array } }] *)
  | Stop
  | View of { page : float; last : float }
      (** [{ cmd: 'view', page, last }]: the page shown, the last in the
          viewport (that page if not given) *)
  | Power of bool  (** [{ cmd: 'power', low }] *)
  | Converge of bool
      (** [{ cmd: 'converge', on }]: the passes at the end of the document,
          until they settle *)
  | Bibliography of bool
      (** [{ cmd: 'bibliography', on }]: the passes off, they turn on by
          themselves when the bibliography changes *)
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
  | Converged of id  (** the passes settled (or gave up): they are off *)
  | Passes of id  (** the passes turned on by themselves (the bibliography changed) *)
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

(* B2 group 2: the page's side (app_compile.ml) *)

(** {1 The page's side}

    The page posts the {!message}s to the worker, and decodes what it
    posts back: the {!reply}s, and the outputs of the engine (posted by
    the engine itself, see post_output in driver/src/rmain.c). *)
module Page : sig
  val id : int -> id
  (** The id of a run or a question (the page numbers them). *)

  val post : Brr_webworkers.Worker.t -> message -> unit
  (** [worker.postMessage(message)]: the bytes of Export transferred. (The
      paths of Files, Start: as keys of objects, the files in this
      order.) *)

  (** The kinds of questions to the engine (tex_query in rmain.c) *)
  type kind = Complete | Prefix | Environments | Definition | Trace

  val kind_of_number : int -> kind
  (** Its number for tex_query (Invalid_argument if none) *)

  (** A question to the engine (see complete.ml): its kind, the place, an
      argument and a flag ("" and 0 when None). *)
  type question = { kind : kind; path : Jstr.t; line : int; column : int; arg : Jstr.t option; flag : int option }

  val ask : Brr_webworkers.Worker.t -> qid:int -> question -> unit
  (** [{ cmd: 'query', qid, kind, path, line, column, arg, flag }] posted. *)

  (** What the worker posts, decoded. *)
  type event =
    | Output of { channel : int; offset : int; data : Brr.Tarray.uint8; version : int option }
        (** [{ command: 'output', channel, offset, data, version }]: bytes of an
            output of the engine, at an offset (data: their buffer) *)
    | Answer of { qid : int; fields : Jstr.t list option }
    | Page of int
    | Ready
    | Done
    | Converged
    | Passes
    | Outputs of { id : int option; put : (Jstr.t * Brr.Tarray.uint8) list; remove : Jstr.t list; all : bool }
    | Exported of { pdf : Brr.Tarray.uint8 option; log : Jstr.t; message : Jstr.t option }
        (** (log: "" if not given; message: why there is no PDF) *)
    | Paused
    | Shown of int
    | Typing of { id : int option; page : int }
    | Idled of { id : int option; ms : float }
    | Failed of Jstr.t option
    | Prefetch of string list
    | Downloads of { name : string option; count : int }
    | File of { name : string; data : Brr.Tarray.uint8 }
    | Network of { name : Jstr.t; detail : Jstr.t }
    | Unchanged
    | Result of { id : int option; success : bool; fatal : Jstr.t option }
        (** (fatal: None if empty) *)
    | Error of { id : int option; loading : bool; message : Jstr.t; stack : Jstr.t option }
        (** loading: the error has no id (undefined), the engine could not
            load; id: that of a run (None: not an integer) *)
    | Unknown  (** another command, or none *)

  (** The ids of {!event}: None when not an integer (null...). *)

  val on_event : Brr_webworkers.Worker.t -> (raw -> event -> unit) -> unit
  (** [worker.onmessage]: f of each message (not of those that are not
      objects), as it came (for the console) and decoded. *)

  (** An uncaught error of the worker (an ErrorEvent), or its script not
      loaded (a plain Event: no message nor place). *)
  type error = {
    not_loaded : bool;  (** the script of the worker did not load *)
    message : Jstr.t;  (** "" if none *)
    stack : Jstr.t;  (** of its error if any, else "filename:lineno:colno" *)
    event : raw;  (** the event, for the console *)
  }

  val on_error : Brr_webworkers.Worker.t -> (error -> unit) -> unit
  (** [worker.onerror] *)
end
