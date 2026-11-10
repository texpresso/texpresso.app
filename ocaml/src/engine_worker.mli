(** The entry of the engine's worker (app/ocaml-worker.js, imported by
    app/worker.js, a module worker): gives
    globalThis.texpresso_ocaml.worker.main(BUNDLES, DEFAULT_BUNDLE), which
    worker.js calls with the bundles of config.js (worker.ml). *)
