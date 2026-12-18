(* (see config.mli) *)

let v = ref Jv.undefined
let get name = Jv.get !v name
let set = Exports.of_jv (Jv.callback ~arity:1 (fun config -> v := config; Jv.undefined))

let text x = Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| x |])
let truthy_text x = if Js.truthy x then Some (text x) else None
let array_from x = Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| x |])

let bundles () = Engine_messages.bundle_list (Engine_messages.bundles_of_jv (get "BUNDLES"))
let bundle name =
  Engine_messages.bundle (Engine_messages.bundles_of_jv (get "BUNDLES")) (Some (Jstr.to_string name))
let default_bundle () = Jv.to_jstr (get "DEFAULT_BUNDLE")
let engines () =
  List.map (fun e -> Jv.to_jstr (Jv.Jarray.get e 0), text (Jv.Jarray.get e 1))
    (array_from (Jv.call (get "ENGINES") "entries" [||]))
let engine_title name = Jv.to_option text (Jv.call (get "ENGINES") "get" [| Jv.of_jstr name |])
let default_engine () = Jv.to_jstr (get "DEFAULT_ENGINE")

let signaling_url () = truthy_text (get "SIGNALING_URL")
let ice_servers () = Webrtc.Ice_servers.of_jv (get "ICE_SERVERS")
let mailbox_urls () = let urls = get "MAILBOX_URLS" in if Jv.is_undefined urls then [] else List.map text (array_from urls)
let feedback_url () = truthy_text (get "FEEDBACK_URL")
let crash_url () = truthy_text (get "CRASH_URL")

type dropbox = {
  app_key : Jstr.t option;
  api : Jstr.t option;
  content : Jstr.t option;
  notify : Jstr.t option;
  authorize : Jstr.t option;
}

let dropbox () =
  let d = get "DROPBOX" in
  if Jv.is_none d then None
  else
    let f k = let x = Jv.get d k in if Jv.is_none x then None else Some (text x) in
    Some { app_key = f "appKey"; api = f "api"; content = f "content"; notify = f "notify"; authorize = f "authorize" }

let github () =
  let g = get "GITHUB" in
  if Jv.is_null g then None else if Jv.is_undefined g then Some (Jstr.v "https://api.github.com") else Some (Jv.to_jstr g)
let channel () =
  let c = get "CHANNEL" in
  if Jv.is_none c then None else Some (text (Jv.get c "label"), text (Jv.get c "title"))
let debug () = Js.truthy (get "DEBUG")
let version () = text (get "VERSION")
let has_version () = Js.truthy (get "VERSION")
