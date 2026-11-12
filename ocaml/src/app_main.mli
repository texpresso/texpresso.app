(** The main thread of the page: the sections of the app (app_*.ml) set up
    in order, and the console API (window.texpresso). The state they share
    is in app.ml.

    The project files live here (and in IndexedDB, see project.ml); they
    are shared with the worker of the engine, which resolves lookups in
    user files first, then in the bundle. *)

val exports : Exports.t
(** The entry point of index.html: [texpresso_ocaml.app.main()] *)
