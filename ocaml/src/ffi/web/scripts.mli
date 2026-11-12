(** The sources of the app a worker loads as it needs them (minted's data,
    highlight.js): fetched next to the app and run by eval, or by the
    hooks the worker may be given instead, as the VS Code extension's is
    (whose files are not reachable, and whose CSP forbids eval):
    [texpresso_load] (path → a promise of its text) and
    [texpresso_run_script] (text → a promise). *)

val fetch_text : string -> Jstr.t Fut.or_error
(** The text of a file of the app (a path relative to its root). *)

val run : Jstr.t -> unit Fut.or_error
(** Runs a classic script, its globals those of the worker. *)
