(** The engine without JSPI: an instance in a thread of its own (a worker
    of the engine's worker, app/engine-thread.js), which blocks in its
    imports ([Atomics.wait]) while this worker answers them. The worker
    calls its exports and reads and writes its memory through a
    SharedArrayBuffer, when the thread waits: what it does with an
    instance suspended by JSPI. Needs a cross-origin isolated page.

    The engine is the build with JSPI: in the thread, [Suspending] and
    [promising] are the identity. *)

val available : unit -> bool
(** SharedArrayBuffer is there, and the page is cross-origin isolated. *)

type instance
(** An instance of a module in its thread (a thread per module: an instance
    replaces the one before). *)

val instantiate : ?print_err:(Jstr.t -> unit) -> glue:string -> compiled:Jv.t -> unit -> instance Fut.or_error
(** A new instance of the module whose glue (its .js, an absolute URL) is
    [glue], compiled as [compiled]. *)

val call : instance -> string -> Jv.t array -> Jv.t
(** [Module[name](...args)], done in the thread (and ["heapLength"]: the
    size of its memory); blocks until the thread does it (between runs, or
    in an import, or at its next poll). Throws the error of the thread. *)

val has : instance -> string -> bool
(** The instance has a function of that name. *)

val heap_length : instance -> float
(** The size of its memory, in bytes. *)

val write : instance -> float -> Brr.Tarray.uint8 -> unit
(** The bytes written at an address of its memory. *)

val read : instance -> float -> int -> Brr.Tarray.uint8
(** A copy of the bytes at an address of its memory. *)

val start : instance -> string -> Jv.t array -> Jv.Promise.t
(** An export that runs ([tex_start], [tex_resume], [xdvipdfmx_export]):
    the promise of its value, rejected with its error (an unwind of the
    engine as [{unwind, reason, message}], a trap as a RuntimeError). Its
    imports call the functions of the host meanwhile. *)

val set_host : instance -> Jv.t -> unit
(** The host ([Module.host] with JSPI): the object whose functions answer
    the imports, now or with a promise. *)

val set_session : instance -> Jv.t -> unit
(** [Module.session]: its [fatal] is set as the engine's is. *)
