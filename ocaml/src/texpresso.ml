(* The modules of the app ported to OCaml: their exports, in
   globalThis.texpresso_ocaml, re-exported by the modules of the same names
   (app/ui/diagnostics.js...) *)
let () =
  Jv.set Jv.global "texpresso_ocaml" (Jv.obj [|
      "diagnostics", Diagnostics.exports; "edits", Edits.exports; "tags", Tags.exports;
    |])
