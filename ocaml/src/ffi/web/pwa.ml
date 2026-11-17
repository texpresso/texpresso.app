(* The page as an installable app (see pwa.mli) *)

let register_service_worker path ~on_error =
  let sw = Jv.get (Jv.get Jv.global "navigator") "serviceWorker" in
  if not (Jv.is_none sw) then
    ignore (Jv.call (Jv.call sw "register" [| Jv.of_string path |]) "catch" [| Jv.callback ~arity:1 (fun err ->
        on_error (Jv.to_error err); Jv.undefined) |])

(* (a key of the session: once per tab) *)
let isolate_once path =
  let nav = Jv.get Jv.global "navigator" in
  let sw = Jv.get nav "serviceWorker" in
  let session = Jv.get Jv.global "sessionStorage" in
  let key = Jv.of_string "texpresso.isolating" in
  let tried () = try Js.truthy (Jv.call session "getItem" [| key |]) with Jv.Error _ -> true in
  if Jv.is_none sw || tried () then false
  else begin
    (try ignore (Jv.call session "setItem" [| key; Jv.of_string "1" |]) with Jv.Error _ -> ());
    let reload () = ignore (Jv.call (Jv.get Jv.global "location") "reload" [||]) in
    let on_change = Jv.callback ~arity:1 (fun _ -> reload (); Jv.undefined) in
    ignore (Jv.call sw "addEventListener" [| Jv.of_string "controllerchange"; on_change |]);
    ignore (Jv.call (Jv.call sw "register" [| Jv.of_string path |]) "catch" [| Jv.callback ~arity:1 (fun _ -> Jv.undefined) |]);
    (* (controlled already: by a worker that has added the headers since
       this page was loaded, or will not: tried once) *)
    ignore (Jv.call (Jv.get sw "ready") "then" [| Jv.callback ~arity:1 (fun _ ->
        if Jv.is_some (Jv.get sw "controller") then reload ();
        Jv.undefined) |]);
    true
  end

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
