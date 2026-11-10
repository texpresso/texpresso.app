(** Crash reports: the engine failing (a wasm trap, an exception of the
    worker), failing to load, and the uncaught errors of the app's own
    scripts, sent to the crash url (config.js; saved by
    cloudflare/crashes.js). TeX's errors are the document's, not crashes. A
    report has the error and its stack, the version of the app, the bundle,
    the engine's backend, the browser (user agent) and the id of this
    browser (as feedback), never the document.

    Throttled: a crash (same kind, message and first frame) is sent once a
    day from a browser, with how many times it happened since; at most 5
    reports from a page. The server merges repeats too. Set up by app_start. *)

val setup :
  url:string -> version:string -> bundle:(unit -> Jstr.t) -> backend:(unit -> Jv.t) -> enabled:(unit -> bool) ->
  string -> Jstr.t -> Jstr.t -> unit
(** [setup ~url ~version ~bundle ~backend ~enabled] listens to the uncaught
    errors and rejections of the page coming from the app's scripts, and
    returns [report kind message stack], for the other crashes ("engine",
    "load"...). [bundle ()], [backend ()], [enabled ()]: the current values
    (nothing is sent while disabled). *)
