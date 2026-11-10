let register () =
  Jv.set Jv.global "texpresso_ocaml" (Jv.obj [|
      "codemirror", Cm.set_bundle; "config", Config.set; "project", Project.exports; "mailbox", Mailbox.exports;
      "app", Jv.obj [| "main", App_main.exports |];
    |])
