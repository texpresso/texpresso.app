(* The entry of the page (app/ocaml.js): globalThis.texpresso_ocaml, with
   what index.html gives (the CodeMirror bundle, config.js) and calls (the
   app), what import.html calls (Project.bring) and what the tests of the
   mailbox load (app/ui/mailbox.js). The workers have their entries:
   engine_worker.ml, spell_checker.ml. *)
let () =
  Jv.set Jv.global "texpresso_ocaml" (Jv.obj [|
      "codemirror", Cm.set_bundle; "config", Config.set; "project", Project.exports; "mailbox", Mailbox.exports; "app", Jv.obj [| "main", App_main.exports |];
    |])
