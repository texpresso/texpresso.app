(** The engine side: the worker (started, restarted), its runs, its
    messages; the compilation loop (live preview: edits trigger a
    compilation, and pages are rendered as soon as the engine outputs them;
    with the JSPI backend, a single run lasts the whole session, changed
    files are sent to the engine, which rolls back to a snapshot before the
    first change; otherwise each change starts a new run, at most one
    running, plus one pending with the latest files); the rendering of the
    output, the view and the power sent to the engine; the export of the
    PDF. Its state is App's (the compilation). *)

val ready : bool ref
(** The worker said it is ready *)

val incremental : bool ref
(** The worker keeps runs alive (JSPI backend) *)

val start_worker : unit -> unit
(** The worker started (the backend of the address, ?backend=jspi|sync,
    with the bundle and the engine) *)

val run : Jv.t -> Jv.t
(** A run of a main file, from scratch (a promise of its end; the console
    API) *)

val compile : unit -> unit Fut.t
(** The latest files sent; a run started if there is none *)

val request_compile : unit -> unit
(** A compilation after an edit, debounced *)

val idle : unit -> Jv.t
(** A promise resolved once all changes have been compiled and rendered *)

val render_pages : unit -> Jv.t
(** The output rendered (a promise of the number of pages) *)

val send_power : unit -> unit
(** The low power setting sent to the engine *)

val export_pdf : ?download:bool -> unit -> Jv.t Fut.t
(** The PDF made by xdvipdfmx in the worker, once compiled, downloaded by
    default: [{ pdf, log, left }] (left: the files of the log it left out),
    null if there is nothing yet or an export is going on *)

val setup : unit -> unit
