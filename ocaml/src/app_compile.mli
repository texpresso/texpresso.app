(** The engine side: the worker (started, restarted), its runs, its
    messages; the compilation loop (live preview: edits trigger a
    compilation, and pages are rendered as soon as the engine outputs them;
    a single run lasts the whole session, changed files are sent to the
    engine, which rolls back to a snapshot before the first change); the
    rendering of the
    output, the view and the power sent to the engine; the export of the
    PDF; the questions to the engine ({!App.ask_engine}). Its state is
    App's (the compilation). *)

val start_worker : unit -> unit
(** The worker started (with the bundle and the engine) *)

(** How a run ended: as the engine said (fatal: a fatal error of TeX) *)
type run_end = Success of bool | Fatal of Jstr.t

(** A run that failed: the worker said so (with its stack), or it was
    restarted *)
type run_failure = { message : Jstr.t; from_worker : bool; worker_stack : Jstr.t option }

val run : Jstr.t -> (run_end, run_failure) result Fut.t
(** A run of a main file, from scratch (its end; the console API) *)

val compile : unit -> unit Fut.t
(** The latest files sent; a run started if there is none *)

val request_compile : unit -> unit
(** A compilation after an edit, debounced *)

val idle : unit -> unit Fut.t
(** Determined once all changes have been compiled and rendered *)

val render_pages : unit -> int Fut.t
(** The output rendered (the number of pages) *)

val send_power : unit -> unit
(** The low power setting sent to the engine *)

(** A PDF made: the PDF (none if xdvipdfmx failed), the log of xdvipdfmx,
    the files of the log it left out *)
type export = { pdf : Brr.Tarray.uint8 option; log : Jstr.t; left : Jstr.t list }

val export_pdf : ?download:bool -> unit -> export option Fut.t
(** The PDF made by xdvipdfmx in the worker, once compiled, downloaded by
    default; None if there is nothing yet or an export is going on *)

val setup : unit -> unit

val ask : Engine_messages.Page.question -> Jstr.t list option Fut.t
(** A question to the engine (see complete.ml): its fields, None without an
    engine (or after 3 s) *)

val rebuild : unit -> unit
(** The document compiled again from scratch (the auxiliary files of the
    run forgotten). *)

val passes : unit -> bool
val set_passes : bool -> unit
(** The passes at the end of the document (the button ↻): whether
    they run; turned on, they run at once if the engine is idle *)

val send_passes_mode : unit -> unit
(** The setting passes (when they run by themselves) to the engine. *)
