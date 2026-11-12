let register () =
  Exports.register "texpresso_ocaml" (Exports.obj [
      "codemirror", Cm.set_bundle; "config", Config.set; "project", Project_js.exports;
      "mailbox", Mailbox_protocol.export Mailbox.api;
      "app", Exports.obj [ "main", App_main.exports ];
    ])
