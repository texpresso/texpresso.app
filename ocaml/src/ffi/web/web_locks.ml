(* The locks of the browser (see web_locks.mli) *)

let locks () = Jv.get (Jv.get Jv.global "navigator") "locks"
let supported () = Js.truthy (locks ())

type mode = Wait | If_available | Steal

let hold name mode ~granted ~lost =
  let options = match mode with
    | Wait -> Jv.obj [||]
    | If_available -> Jv.obj [| "ifAvailable", Jv.true' |]
    | Steal -> Jv.obj [| "steal", Jv.true' |] in
  let request = Jv.call (locks ()) "request" [| Jv.of_jstr name; options; Jv.callback ~arity:1 (fun lock ->
      if Jv.is_none lock then begin granted None; Jv.undefined end
      else
        (* Held until the promise returned is resolved *)
        Jv.new' (Jv.get Jv.global "Promise") [| Jv.callback ~arity:2 (fun resolve _ ->
            granted (Some (fun () -> ignore (Jv.apply resolve [||])));
            Jv.undefined) |]) |] in
  ignore (Jv.call request "catch" [| Jv.callback ~arity:1 (fun _ -> lost (); Jv.undefined) |])
