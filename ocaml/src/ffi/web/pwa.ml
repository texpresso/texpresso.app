(* The page as an installable app (see pwa.mli) *)

let register_service_worker path ~on_error =
  let sw = Jv.get (Jv.get Jv.global "navigator") "serviceWorker" in
  if not (Jv.is_none sw) then
    ignore (Jv.call (Jv.call sw "register" [| Jv.of_string path |]) "catch" [| Jv.callback ~arity:1 (fun err ->
        on_error (Jv.to_error err); Jv.undefined) |])

let on_launch f =
  let launch_queue = Jv.get Jv.global "launchQueue" in
  if not (Jv.is_none launch_queue) then
    ignore (Jv.call launch_queue "setConsumer" [| Jv.callback ~arity:1 (fun params ->
        let url = Jv.get params "targetURL" in
        f (if Js.truthy url then Some (Jv.to_jstr url) else None);
        Jv.undefined) |])

type offer = Jv.t

let on_offer f =
  ignore (Jv.call Jv.global "addEventListener" [| Jv.of_string "beforeinstallprompt"; Jv.callback ~arity:1 (fun e ->
      ignore (Jv.call e "preventDefault" [||]);
      f e;
      Jv.undefined) |])

let prompt offer =
  let r = match offer with Some p -> Jv.call p "prompt" [||] | None -> Jv.undefined in
  Fut.of_promise ~ok:ignore (Jv.call (Jv.get Jv.global "Promise") "resolve" [| r |])
