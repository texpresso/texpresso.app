let register () =
  Exports.register "texpresso_ocaml" (Exports.obj [
      "codemirror", Cm.set_bundle; "config", Config.set;
      "mailbox", Mailbox_protocol.export Mailbox.api;
      "app", Exports.obj [ "main", App_main.exports ];
    ])
