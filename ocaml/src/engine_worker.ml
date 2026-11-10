(* The entry of the engine's worker (app/worker.js, a module worker):
   globalThis.texpresso_ocaml.worker.main(BUNDLES, DEFAULT_BUNDLE) *)
let () =
  Jv.set Jv.global "texpresso_ocaml" (Jv.obj [|
      "worker", Jv.obj [| "main", Jv.callback ~arity:2 (fun bundles default_bundle ->
          Worker.main bundles default_bundle; Jv.undefined) |] |])
