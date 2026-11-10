(** The engine's worker: runs the engine (XeLaTeX, or LuaLaTeX with
    [worker.js?engine=luatex]) on the project, away from the page, and
    answers the messages of the page (app_compile.ml): files and edits in,
    output, logs and the clock out. The files the engine reads are found
    here: the user files the page sends, then the files of the bundle of the
    project, fetched where config.js says (prefetch.ml). With JSPI the runs
    are incremental: the engine rolls back to the snapshot before the first
    change. Started by engine_worker.ml. *)

val main : Jv.t -> Jv.t -> unit
(** [main bundles default_bundle]: run, with the bundles of config.js (a
    Map of JavaScript, name → bundle) and the name of the default one
    ([worker.js?bundle=NAME] chooses another). *)
