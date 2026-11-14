(* The data of the feedback chat *)

let random_uuid () = Jv.to_jstr (Jv.call (Jv.get Jv.global "crypto") "randomUUID" [||])

let session_uid = ref None
let browser_uid key =
  try
    let storage = Local_storage.storage () in
    match Jv.to_option Jv.to_jstr (Jv.call storage "getItem" [| Jv.of_string key |]) with
    | Some uid when not (Jstr.is_empty uid) -> uid
    | _ ->
      let uid = random_uuid () in
      ignore (Jv.call (Local_storage.storage ()) "setItem" [| Jv.of_string key; Jv.of_jstr uid |]);
      uid
  with Jv.Error _ ->
    match !session_uid with Some u -> u | None -> let u = random_uuid () in session_uid := Some u; u

let str x = Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| x |])
let opt_str x = if Jv.is_none x then None else Some (str x)
let number x = if Js.Str.equal (Jv.typeof x) (Jstr.v "number") then Jv.to_float x else Float.nan
let get o k = if Jv.is_none o then Jv.undefined else Jv.get o k

type contact = { name : Jstr.t option; email : Jstr.t option }

let load_contact key =
  let o = Local_storage.load key (Jv.obj [||]) in
  { name = opt_str (get o "name"); email = opt_str (get o "email") }

let opt_jstr = function Some s -> Jv.of_jstr s | None -> Jv.undefined
let save_contact key c = Local_storage.save key (Jv.obj [| "name", opt_jstr c.name; "email", opt_jstr c.email |])

let load_log key =
  let l = Local_storage.load key (Jv.of_list Fun.id []) in
  try Jv.to_list (fun i -> str (get i "text"), number (get i "at")) l with Jv.Error _ -> []

let save_log key log =
  Local_storage.save key (Jv.of_list (fun (text, at) -> Jv.obj [| "text", Jv.of_jstr text; "at", Jv.of_float at |]) log)

type corner = { x : string; y : string; dx : float; dy : float }
type size = { w : float; h : float }
type geometry = { corner : corner option; sizes : (string * size) list }

let load_geometry key =
  let g = Local_storage.load key (Jv.obj [||]) in
  let c = get g "corner" in
  let corner =
    if Js.truthy c then Some { x = Jstr.to_string (str (Jv.get c "x")); y = Jstr.to_string (str (Jv.get c "y"));
                               dx = number (Jv.get c "dx"); dy = number (Jv.get c "dy") }
    else None in
  let s = get g "sizes" in
  let sizes =
    if Jv.is_none s then []
    else
      try
        List.filter_map (fun e ->
            let size = Jv.Jarray.get e 1 in
            if Js.truthy size then Some (Jv.to_string (Jv.Jarray.get e 0), { w = number (Jv.get size "w"); h = number (Jv.get size "h") })
            else None)
          (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Object") "entries" [| s |]))
      with Jv.Error _ -> [] in
  { corner; sizes }

let save_geometry key g =
  let o = Jv.obj [||] in
  Option.iter (fun c ->
      Jv.set o "corner" (Jv.obj [| "x", Jv.of_string c.x; "y", Jv.of_string c.y; "dx", Jv.of_float c.dx; "dy", Jv.of_float c.dy |]))
    g.corner;
  if not (List.is_empty g.sizes) then begin
    let s = Jv.obj [||] in
    List.iter (fun (k, z) -> Jv.set s k (Jv.obj [| "w", Jv.of_float z.w; "h", Jv.of_float z.h |])) g.sizes;
    Jv.set o "sizes" s
  end;
  Local_storage.save key o

type message = { message : Jstr.t; contact : contact; uid : Jstr.t; version : string; bundle : Jstr.t; website : Jstr.t }
type reply = { ok : bool; error : Jstr.t option }

let post ~url:to_ m =
  let body = Jv.obj [| "message", Jv.of_jstr m.message |] in
  Option.iter (fun n -> Jv.set body "name" (Jv.of_jstr n)) m.contact.name;
  Option.iter (fun e -> Jv.set body "email" (Jv.of_jstr e)) m.contact.email;
  Jv.set body "uid" (Jv.of_jstr m.uid);
  Jv.set body "version" (Jv.of_string m.version);
  Jv.set body "bundle" (Jv.of_jstr m.bundle);
  Jv.set body "website" (Jv.of_jstr m.website);
  let open Brr_io.Fetch in
  let init = Request.init ~method':(Jstr.v "POST")
      ~headers:(Headers.of_assoc [ Jstr.v "Content-Type", Jstr.v "application/json" ])
      ~body:(Body.of_jstr (Jv.to_jstr (Jv.call Dom.json "stringify" [| body |]))) () in
  Fut.bind (Js_error.guard (fun () -> url ~init (Jstr.v to_))) (function
      | Error _ -> Fut.return { ok = false; error = Some (Jstr.v "Not sent: check the connection.") }
      | Ok resp ->
        Fut.map (function
            | Ok r -> { ok = Js.truthy (Jv.get r "ok"); error = opt_str (Jv.get r "error") }
            | Error _ -> { ok = false; error = Some (Jstr.v (Printf.sprintf "HTTP %d" (Response.status resp))) })
          (Js_error.guard (fun () -> Body.json (Response.as_body resp))))

(* Parsed as Date does (ISO dates and times; NaN if not) *)
let parse_date s = Jv.to_float (Jv.call (Jv.get Jv.global "Date") "parse" [| Jv.of_jstr s |])

(* GET url, as JSON; None when it fails (offline, not JSON, an HTTP error) *)
let get_json to_ : Jv.t option Fut.t =
  let open Brr_io.Fetch in
  let init = Request.init ~cache:Request.Cache.no_cache () in
  Fut.bind (Js_error.guard (fun () -> url ~init (Jstr.v to_))) (function
      | Error _ -> Fut.return None
      | Ok resp when not (Response.ok resp) -> Fut.return None
      | Ok resp ->
        Fut.map (function Ok j -> Some j | Error _ -> None)
          (Js_error.guard (fun () -> Body.json (Response.as_body resp))))

type item = { id : Jstr.t; at : float; text : Jstr.t }

let items f j = try Jv.to_list f j |> List.filter (fun i -> not (Float.is_nan i.at)) with Jv.Error _ -> []

let get_news ~url =
  Fut.map (Option.map (items (fun e ->
      let date = str (get e "date") and text = str (get e "text") in
      (* (a day alone: its start here, not in UTC as Date.parse reads it) *)
      let local = if Jstr.length date = 10 then Jstr.append date (Jstr.v "T00:00") else date in
      { id = Jstr.concat [ Jstr.v "n"; date; Jstr.v " "; text ]; at = parse_date local; text })))
    (get_json url)

let get_replies ~url uid =
  let sep = if String.contains url '?' then "&" else "?" in
  let url = url ^ sep ^ "uid=" ^ Jstr.to_string (Jv.to_jstr (Jv.apply (Jv.get Jv.global "encodeURIComponent") [| Jv.of_jstr uid |])) in
  Fut.map (function
      | Some j when Js.truthy (get j "ok") ->
        Some (items (fun r -> { id = Jstr.append (Jstr.v "r") (str (get r "id")); at = parse_date (str (get r "at"));
                                text = str (get r "message") }) (get j "replies"))
      | _ -> None)
    (get_json url)

let load_seen key =
  match Local_storage.get_item key with
  | None -> None
  | Some _ -> (try Some (Jv.to_list Jv.to_jstr (Local_storage.load key (Jv.of_list Fun.id []))) with Jv.Error _ -> Some [])

let save_seen key ids = Local_storage.save key (Jv.of_list Jv.of_jstr ids)
