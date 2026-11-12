(* The shared state of App (app.ml) as values of JavaScript, for the
   sections not typed yet: each opens it after App. (Wave B of the FFI
   extraction, B2, removes it as the sections are typed.) *)

let str x = Jv.to_jstr (Jv.call Jv.global "String" [| x |])
let decode bytes = App.decode (Brr.Tarray.of_jv bytes)
let editor () = Cm_jv.view (App.editor ())
let states = Js_map.to_jv App.states
let state_texts = Js_map.to_jv App.state_texts
let edited = Js_set.to_jv App.edited
let pending_put = Js_set.to_jv App.pending_put
let pending_remove = Js_set.to_jv App.pending_remove
let editor_state path = match App.editor_state path with Some s -> Cm_jv.state s | None -> Jv.undefined
let editor_theme = lazy (Cm_jv.compartment (Lazy.force App.editor_theme))
let editor_keys = lazy (Cm_jv.compartment (Lazy.force App.editor_keys))
let editor_spell = lazy (Cm_jv.compartment (Lazy.force App.editor_spell))
let log_shown () = Brr.Tarray.to_jv (App.log_shown ())
let diag_shown () = Brr.Tarray.to_jv (App.diag_shown ())
let hash_params () = Brr.Uri.Params.to_jv (App.hash_params ())
let outputs () = Js_map.to_jv (App.outputs ())
let kept () = Idb.Value.to_jv (App.kept ())
let worker_jv () = match !App.worker with Some w -> Brr_webworkers.Worker.to_jv w | None -> Jv.null
let ask_engine q = Fut.map (Result.map Json_value.to_json) (App.ask_engine (Json_value.of_json q))
let state_of path = Cm_jv.state (App.state_of path)
