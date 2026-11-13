(** The problems of the runs as the engine emits them, through its
    backtracks: a problem of a run before that the engine has not emitted
    again stays while the engine has not passed the place it was emitted
    at (its progress then, the clock of the input: see CHAN_PROGRESS in
    rmain.c), so that the problems of the parts not compiled again yet do
    not flicker; at the end of the run, those not emitted again go. *)

type t

val create : unit -> t

(** [update t ~progress ~diag ~log]: the problems of the diagnostics and
    of the log now, each in the order of emission. Those of before up to
    the first that differs (by place and message, not severity) stay as
    they were emitted; the ones after it are those of a run before (put
    aside); the new ones are emitted at [progress] (None: unknown, after
    a backtrack). *)
val update : t -> progress:int option -> diag:Diagnostics.problem list -> log:Diagnostics.problem list -> unit

(** The problems to show: those emitted, then those of a run before that
    the engine has not passed (all of them while its progress is
    unknown), without the trace of their errors (the engine has them no
    more). *)
val shown : t -> progress:int option -> Diagnostics.problem list

(** Whether problems of a run before are shown (they go as the engine
    progresses) *)
val has_stale : t -> bool

(** The end of the run: the problems of before not emitted again go *)
val finish : t -> unit
