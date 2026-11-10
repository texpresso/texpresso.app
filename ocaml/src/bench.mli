(** The page with the hot paths exposed to the benchmarks
    (globalThis.texpresso_bench, besides what page.ml registers), timed from
    JavaScript with the same inputs as the former JavaScript modules. Not
    part of the app: built with [dune build ./src/bench.bc.js] and served in
    place of ocaml.js. *)
