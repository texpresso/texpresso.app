(** What the page's script gives JavaScript, in globalThis.texpresso_ocaml:
    what index.html gives (the CodeMirror bundle, config.js) and calls (the
    app: app.main), what import.html calls (project.bring) and what the
    tests of the mailbox load (app/ui/mailbox.js). The entries of the page
    (texpresso.ml) and of the benchmarks (bench.ml) register it. *)

val register : unit -> unit
(** Set globalThis.texpresso_ocaml. *)
