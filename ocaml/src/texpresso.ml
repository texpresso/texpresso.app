(* The modules of the app ported to OCaml: their exports, in
   globalThis.texpresso_ocaml, re-exported by the modules of the same names
   (app/ui/diagnostics.js...) *)
let () =
  Jv.set Jv.global "texpresso_ocaml" (Jv.obj [|
      "diagnostics", Diagnostics.exports; "beamer", Beamer.exports; "sha256", Sha256.exports; "zip", Zip.exports; "prefetch", Prefetch.exports; "tfm", Tfm.exports; "color", Color.exports; "type1", Type1.exports; "xdv", Xdv.exports;
      "testing", Jv.obj [| "pdfobj", Pdfobj.testing; "fonts", Fonts.testing; "shading", Shading.testing; "pdfcode", Pdfcode.testing; "xdv", Xdv.testing |]; "edits", Edits.exports; "minted", Minted.exports; "worker", Worker.exports; "ai", Ai.exports; "review", Review.exports; "menubar", Menubar.exports; "hunspell", Hunspell.exports; "assistTools", Assist_tools.exports; "feedback", Feedback.exports; "crashes", Crashes.exports; "codemirror", Cm.set_bundle; "authors", Authors.exports; "config", Config.set; "project", Project.exports; "sync", Sync.exports; "folder", Folder.exports; "dropbox", Dropbox.exports; "github", Github.exports; "hints", Hints.exports; "complete", Complete.exports; "spell", Spell.exports; "mailbox", Mailbox.exports; "agent", Agent.exports; "assist", Assist.exports; "collab", Collab.exports; "app", App_bridge.exports;
    |])
