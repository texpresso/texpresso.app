(** The Emscripten modules of the engine (dxetex-bin-jspi.js and .wasm,
    dluatex-bin-jspi for LuaTeX; driver/src/rmain.c) and of xdvipdfmx
    (xdvipdfmx.js and .wasm), linked with JSPI: the engine runs
    synchronously, and its imports may answer with a promise, its stack
    suspended until it settles (the exports that may suspend return a
    promise). An instance calls the functions of [Module.host] (the host,
    see {!set_host}), and reads [Module.session] (see {!set_session}).

    Without JSPI, in a cross-origin isolated page (or with [?backend=sab]),
    an instance runs in a thread of its own instead ({!threaded},
    Engine_thread), with the same functions: its imports wait there for
    the host's answers, and the calls of its exports, the reads and writes
    of its memory are done there (those of the memory are copies).

    Pointers and sizes are ints, offsets in {!heap}. *)

(** {1 Promises for the engine} *)

(** The promises its imports answer with (JavaScript promises: their
    values must not be thenables, as no OCaml value is). *)
module Promise : sig
  type 'a t

  val resolve : 'a -> 'a t
  (** [Promise.resolve(v)] *)

  val bind : 'a t -> ('a -> 'b t) -> 'b t
  (** [p.then(f)] *)

  val create : (('a -> unit) -> (exn -> unit) -> unit) -> 'a t
  (** [new Promise((resolve, reject) => ...)]: rejected with the error of a
      JavaScript exception, or with the text of an OCaml one. *)

  val create_from : (('a t -> unit) -> (exn -> unit) -> unit) -> 'a t
  (** {!create}, resolved as the promise given to resolve settles. *)

  val of_fut : 'a Fut.t -> 'a t
  (** Resolved with the value of the future. *)

  val next_task : unit -> unit t
  (** Resolved in a task of its own (a message of a MessageChannel), after
      the events waiting: a yield to the event loop without the clamping
      of nested timers (4 ms). *)
end

(** What an import answers: a value now, or later (the engine suspended
    until then). *)
type answer = Now of int | Later of int Promise.t

(** {1 Loading} *)

type factory
(** The factory of a module (the default export of its .js). *)

val import_factory : string -> factory Fut.or_error
(** [(await import(path)).default] (path relative to the root of the
    app). *)

type compiled
(** A compiled WebAssembly module, instantiated as many times as needed. *)

val compile_streaming : string -> compiled Fut.or_error
(** [WebAssembly.compileStreaming(fetch(url))]. *)

val is_compile_error : Js_error.t -> bool
(** An error of [WebAssembly.CompileError] (not the network's). *)

val is_runtime_error : Js_error.t -> bool
(** An error of [WebAssembly.RuntimeError] (the wasm trapped). *)

type t
(** An instance (Emscripten's [Module]). *)

val instantiate : ?print_err:(Jstr.t -> unit) -> factory -> compiled -> t Fut.or_error
(** A new instance of the compiled module, its stderr to [print_err]
    (Emscripten's default: the console). Its import [host_minted], if it
    has one, is suspending (WebAssembly.Suspending), as the glue makes
    those of the files and polls. *)

(** {1 The host} *)

(** An address of the engine's memory, up to 4 GB (past 2 GB, not an int of
    OCaml here). *)
type ptr

val null : ptr
val is_null : ptr -> bool
val ptr_add : ptr -> int -> ptr

(** The functions an instance calls ([Module.host], see driver/src/rmain.c
    and lio.c). *)
type host = {
  lookup : string -> string list -> answer;
  (** [lookup path exts]: the index of the first candidate found (path,
      then path with each extension), see rmain.c; -1 if none. *)
  lookup_nocase : string -> string list -> string option;
  (** After lookup failed: a name matching a candidate when ignoring
      case. *)
  lookup_size : unit -> int;
  (** The size of the file found by the last lookup. *)
  fetch : ptr -> int -> int;
  (** [fetch ptr size]: its contents copied at ptr (at most size bytes);
      1 if done. *)
  poll : int -> int -> answer;
  (** [poll reason cycle]: non-zero to stop. *)
  minted : Jstr.t array -> Jstr.t option -> answer;
  (** [minted args data]: latexminted run (lio_system), the size of its
      answer. *)
  minted_fetch : ptr -> int -> unit;
  (** [minted_fetch ptr size]: the answer copied at ptr. *)
}

val set_host : t -> host -> unit
(** [Module.host] *)

val set_session : t -> fatal:(unit -> string option) -> set_fatal:(string option -> unit)
  -> given:(unit -> int) -> unit
(** [Module.session]: its properties [fatal] (the message of the last
    fatal error, read and written by the glue) and [given] (the version of
    the texts the engine has, read). *)

val set_unwind : t -> unit
(** [Module.Unwind]: the function that makes what the engine throws
    through the wasm frames when it abandons a cycle ([{ unwind: true,
    reason, message }]). *)

val unwind_reason : Js_error.t -> int option
(** The reason of an error made by Unwind, None for another error. *)

val unwind_message : Js_error.t -> string
(** The message of an error made by Unwind. *)

(** {1 The memory} *)

val memory_mb : t -> int
(** The size of the memory now. *)

val write : t -> ptr -> Brr.Tarray.uint8 -> unit
(** The bytes copied at ptr. *)

val write_byte : t -> ptr -> int -> unit

val view : t -> ptr -> int -> Brr.Tarray.uint8
(** [view m ptr n]: the n bytes at ptr, a view of the memory now (no longer
    valid once it grows). *)

val copy : t -> ptr -> int -> Brr.Tarray.uint8
(** {!view}, copied. *)

val read_u32 : t -> ptr -> int
(** The little-endian 32-bit word at ptr (below 2^30 here: lengths). *)

val malloc : t -> int -> ptr
val alloc_buffer : t -> int -> ptr
(** (null when it fails) *)

val free_buffer : t -> ptr -> unit

type stack
val stack_save : t -> stack
val stack_restore : t -> stack -> unit

val utf8_to_string : t -> ptr -> Jstr.t
(** The C string at ptr. *)

(** {1 The exports of the engine (rmain.c)} *)

val tex_start : t -> ptr -> int -> ptr -> int -> int Fut.or_error
(** [tex_start fmt fmt_size name time]: runs (suspending), and returns
    tex_failed, tex_done or tex_restart; an exception, or what Unwind
    made, as an error. *)

val tex_resume : t -> int Fut.or_error
(** After an Unwind: goes on, as tex_start. *)

val tex_seed_output : t -> ptr -> ptr -> int -> unit
(** [tex_seed_output path ptr size] *)

val tex_outputs : t -> ptr
(** The files TeX wrote: their table. *)

val tex_set_file : t -> ptr -> ptr -> int -> int
(** [tex_set_file path ptr size]: 1 if it invalidates part of the run. *)

val tex_patch_file : t -> ptr -> int -> int -> ptr -> int -> int
(** [tex_patch_file path from to ptr size]: 1 if it invalidates part of
    the run, negative if the file cannot be patched. *)

val has_tex_query : t -> bool
val tex_query : t -> int -> ptr -> int -> int -> ptr -> int -> ptr
(** [tex_query kind path line column arg flag]: the answer, or that it
    comes later (its length 0xFFFFFFFF, then its number). *)

val tex_query_answer : t -> int -> ptr
(** [tex_query_answer id]: the answer of the query [id], or that it comes
    later (0xFFFFFFFF), as tex_query gives them. *)

val tex_set_version : t -> int -> unit
(** (nothing when the engine has no tex_set_version) *)

val tex_set_cursor : t -> ptr -> int -> unit
(** [tex_set_cursor path offset] *)

val tex_memory_part : t -> int -> int option
(** The memory in detail (tex_memory_part of rmain.c: 0 the arena, 1 its
    footprint, 2 the blocks kept by their size class, 3 the history, in MB;
    4 the checkpoints live; 5 the outputs, 6 the inputs, in MB); None when
    the engine has no tex_memory_part. *)

val device_memory_gb : unit -> float option
(** [navigator.deviceMemory] (Chromium's, up to 8), if the browser says. *)

val tex_memory : t -> int
(** The memory the engine uses, in MB (tex_memory of rmain.c; 0 if it has
    none). *)

val tex_set_memory_limit : t -> int -> unit
(** In MB. *)

val tex_set_view : t -> int -> int -> unit
(** [tex_set_view first last]: the pages in view (from 0; -1, -1 unknown),
    where snapshots stay close (nothing with an engine without it). *)

val tex_memory_limit : t -> int option
(** The limit now, in MB: grown past the one set when the run holds more
    (None: an engine without it). *)

val tex_set_converge : t -> bool -> unit
(** The passes at the end of the document on (until they settle) or off;
    on, at once if the run is finished (nothing when the engine has no
    tex_set_converge). *)

val tex_set_converge_bibliography : t -> bool -> unit
(** The passes off, whether they turn on by themselves when the
    bibliography changes (its citations, style or databases; nothing when
    the engine has no tex_set_converge_bibliography). *)

val tex_converge_on : t -> bool
(** Whether the passes are on (false when the engine has no
    tex_converge_on). *)

val tex_converge_settled : t -> int
(** How many times the passes settled (or gave up) since the engine
    started (0 when it has no tex_converge_settled). *)

(** {1 The exports of xdvipdfmx} *)

val xdvipdfmx_export : t -> ptr -> int -> float -> int -> int Fut.or_error
(** [xdvipdfmx_export ptr size time compress] (suspending): non-zero when
    it failed. *)

val xdvipdfmx_log : t -> ptr
val xdvipdfmx_pdf : t -> ptr
val xdvipdfmx_pdf_size : t -> int

(* B2 group 6: whether the browser has JSPI, or can run the engine in a
   thread *)

val jspi : unit -> bool
(** [typeof WebAssembly.Suspending === "function"]: the engine can run as
    it is (see worker.ml). *)

val threaded : unit -> bool
(** The instances run in a thread (Engine_thread): [?backend=sab], or no
    JSPI and {!threads_possible} ([?backend=jspi]: never). *)

val threads_possible : unit -> bool
(** SharedArrayBuffer and a cross-origin isolated page. *)
