(* What the page's script gives JavaScript, in globalThis.texpresso_ocaml:
   what index.html gives (the CodeMirror bundle, config.js) and calls (the
   app), what import.html calls (Project.bring) and what the tests of the
   mailbox load (app/ui/mailbox.js) *)
let register () =
  Jv.set Jv.global "texpresso_ocaml" (Jv.obj [|
      "codemirror", Cm.set_bundle; "config", Config.set; "project", Project.exports; "mailbox", Mailbox.exports;
      "app", Jv.obj [| "main", App_main.exports |];
    |])
