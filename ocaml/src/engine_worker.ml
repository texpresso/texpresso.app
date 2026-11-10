let () =
  Jv.set Jv.global "texpresso_ocaml" (Jv.obj [|
      "worker", Jv.obj [| "main", Jv.callback ~arity:2 (fun bundles default_bundle ->
          Worker.main bundles default_bundle; Jv.undefined) |] |])
