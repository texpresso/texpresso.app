(* The modules of the app ported to OCaml: their exports, in
   globalThis.texpresso_ocaml, re-exported by the modules of the same names
   (app/ui/project.js...), and the entries of the workers *)
let () =
  Jv.set Jv.global "texpresso_ocaml" (Jv.obj [|
      "tfm", Tfm.exports; "type1", Type1.exports; "xdv", Xdv.exports;
      "testing", Jv.obj [| "pdfobj", Pdfobj.testing; "fonts", Fonts.testing; "shading", Shading.testing; "pdfcode", Pdfcode.testing; "xdv", Xdv.testing |]; "minted", Minted.exports; "worker", Worker.exports; "spellWorker", Jv.callback ~arity:1 (fun _ -> Spell_worker.main (); Jv.undefined); "codemirror", Cm.set_bundle; "config", Config.set; "project", Project.exports; "mailbox", Mailbox.exports; "app", Jv.obj [| "main", App_main.exports |];
    |])
