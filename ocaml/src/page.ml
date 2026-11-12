let register () =
  Jv.set Jv.global "texpresso_ocaml" (Jv.obj [|
      "codemirror", Cm.set_bundle; "config", Config.set; "project", Project_js.exports; "mailbox", Mailbox_protocol.export Mailbox.api;
      "app", Jv.obj [| "main", App_main.exports |];
    |])
