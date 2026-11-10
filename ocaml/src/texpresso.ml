(* The modules of the app ported to OCaml: their exports, in
   globalThis.texpresso_ocaml, re-exported by the modules of the same names
   (app/ui/diagnostics.js...) *)
let () =
  Jv.set Jv.global "texpresso_ocaml" (Jv.obj [|
      "diagnostics", Diagnostics.exports; "sha256", Sha256.exports; "zip", Zip.exports; "tfm", Tfm.exports; "color", Color.exports; "type1", Type1.exports; "xdv", Xdv.exports;
      "testing", Jv.obj [| "pdfobj", Pdfobj.testing; "fonts", Fonts.testing; "shading", Shading.testing; "pdfcode", Pdfcode.testing; "xdv", Xdv.testing |]; "minted", Minted.exports; "worker", Worker.exports; "menubar", Menubar.exports; "hunspell", Hunspell.exports; "codemirror", Cm.set_bundle; "config", Config.set; "project", Project.exports; "hints", Hints.exports; "complete", Complete.exports; "spell", Spell.exports; "mailbox", Mailbox.exports; "app", App_bridge.exports;
    |])
