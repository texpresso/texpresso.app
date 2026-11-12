(*   connect ()                                  (* from a click: a window to log in *)
     Sync.create project link (Dropbox.remote link) hooks

   The window passes the code on through a BroadcastChannel, not its opener
   (lost on the way when the page was cross-origin isolated). A write
   replaces the revision listed only (otherwise: None, the next pass sees
   both changed), a deletion the revision synced.

   (A port of ui/dropbox.js.) *)

open Brr

module Api = Dropbox_api
module V = Idb.Value

let v = Jstr.v
let guard = Sync.guard
let ( let* ) = Sync.( let* )
let ok = Sync.ok

(* (config.js without the entry, older or written by hand, is fine) *)
let dropbox () = let d = Untyped.value (Config.get "DROPBOX") in if V.is_none d then V.null else d
let setting k default = let d = dropbox () in
  let x = if V.equal d V.null then V.undefined else V.get d k in if V.is_none x then v default else V.to_jstr x
let api () = setting "api" "https://api.dropboxapi.com"
let content () = setting "content" "https://content.dropboxapi.com"
let notify () = setting "notify" "https://notify.dropboxapi.com"
let authorize () = setting "authorize" "https://www.dropbox.com/oauth2/authorize"
let redirect () = v (Js.url "dropbox.html")
let channel_name = "texpresso-dropbox"

let poll_ms = 60000. (* the long poll says sooner *)
let longpoll_s = 120

(* (as the parameters of a request write it) *)
let app_key () = V.text (V.get (dropbox ()) "appKey")

let fail ?retry status summary = Fut.return (Error (Api.error ?retry status summary))

let sleep ms = let fut, set = Fut.create () in ignore (G.set_timeout ~ms (fun () -> set ())); fut
let sleep_ok ms = Fut.map (fun () -> Ok ()) (sleep ms)
let now = Js_more.now

let base64url (bytes : Tarray.uint8) =
  let b = Js_more.btoa (Js.latin1 bytes) in
  let b = Jstr.concat ~sep:(v "-") (Jstr.cuts ~sep:(v "+") b) in
  let b = Jstr.concat ~sep:(v "_") (Jstr.cuts ~sep:(v "/") b) in
  let n = ref (Jstr.length b) in
  while !n > 0 && Js.Str.code_at b (!n - 1) = Char.code '=' do decr n done;
  Jstr.slice ~stop:!n b

(* The account of this browser, as kept in the state store: { access,
   expires, refresh, name } (the tokens as Dropbox gave them) *)
type account = { access : Jstr.t; expires : float; refresh : Jstr.t; name : Jstr.t option }

let truthy s = V.truthy (V.of_jstr s)
let account_of a =
  if not (V.truthy a) then None
  else
    let n = V.get a "name" in
    Some { access = V.to_jstr (V.get a "access"); expires = V.to_float (V.get a "expires");
           refresh = V.to_jstr (V.get a "refresh"); name = (if V.is_none n then None else Some (V.to_jstr n)) }
let account_value a =
  V.obj [| "access", V.of_jstr a.access; "expires", V.of_float a.expires; "refresh", V.of_jstr a.refresh;
           "name", (match a.name with Some n -> V.of_jstr n | None -> V.null) |]

(* (None: not loaded yet) *)
let account : account option option ref = ref None
let refreshing : unit Fut.or_error option ref = ref None

let load_account () =
  match !account with
  | Some a -> ok a
  | None ->
    let* a = Project.state "dropbox" in
    account := Some (Option.bind a account_of);
    ok (Option.get !account)

let save_account a =
  account := Some a;
  Project.set_state "dropbox" (Option.map account_value a)

let token_request params =
  let* response = Api.post (Jstr.append (api ()) (v "/oauth2/token"))
      ~headers:[ "Content-Type", v "application/x-www-form-urlencoded" ]
      (Api.Form (("client_id", app_key ()) :: params)) in
  let* json = Fut.map (function Ok j -> Ok j | Error _ -> Ok Api.empty) (guard (fun () -> Api.json response)) in
  if not (Api.ok response) then fail (Api.status response) (Api.token_error json)
  else ok (Api.token json)

let is_status e codes = match Api.error_status e with Some s -> List.exists (Int.equal s) codes | None -> false

(* A valid access token, refreshed if needed (None: not connected) *)
let access_token ?(force = false) () : Jstr.t option Fut.or_error =
  let usable a = if truthy a.access then Some a.access else None in
  let* acc = load_account () in
  match acc with
  | None -> ok None
  | Some acc when not force && acc.expires > now () +. 60000. -> ok (usable acc)
  | Some acc ->
    let r = match !refreshing with
      | Some r -> r
      | None ->
        let fut, set = Fut.create () in
        refreshing := Some fut;
        let run =
          guard (fun () ->
              let* t = token_request [ "grant_type", v "refresh_token"; "refresh_token", acc.refresh ] in
              let expires = now () +. t.expires_in *. 1000. in
              save_account (Some { acc with access = t.access_token; expires })) in
        Fut.await run (function
            | Ok () -> refreshing := None; set (Ok ())
            | Error err ->
              (* The refresh token revoked (unlinked on dropbox.com): logged out *)
              let logout = is_status err [ 400; 401 ] in
              let after = if logout then guard (fun () -> save_account None) else ok () in
              Fut.await after (fun r ->
                  refreshing := None;
                  set (match r with Ok () -> Error err | Error e -> Error e)));
        fut in
    let* () = r in
    ok (match !account with Some (Some a) -> usable a | _ -> None)

(* A call to the API: rpc (JSON in and out), or content (arg in a header,
   bytes in or out), its answer read by [read]. Token refused: refreshed
   once; too many requests: waited for. *)
let call ?arg ?body host endpoint (read : Api.response -> 'a Fut.or_error) : 'a Fut.or_error =
  let rec attempt n =
    let* token = access_token ~force:(n = 1) () in
    match token with
    | None -> fail 401 (Some (v "not connected"))
    | Some token ->
      let auth = "Authorization", Jstr.append (v "Bearer ") token in
      let headers, payload =
        if Js.Str.equal host (content ()) then begin
          let headers = [ auth; "Dropbox-API-Arg", Api.header arg ] in
          match body with
          | Some b -> headers @ [ "Content-Type", v "application/octet-stream" ], Api.Bytes b
          | None -> headers, Api.No_body
        end else match arg with
          | Some a -> [ auth; "Content-Type", v "application/json" ], Api.Text (Api.to_json a)
          | None -> [ auth ], Api.No_body in
      let* response = Api.post (Jstr.concat [ host; v "/2/"; v endpoint ]) ~headers payload in
      if Api.ok response then read response
      else begin
        let* body_text = Api.text response in
        let summary = Api.error_summary body_text in
        let retry = Api.retry_after response in
        let status = Api.status response in
        (* Expired (or revoked: then the refresh fails too, and logs out) *)
        if status = 401 && n = 0 then attempt (n + 1)
        else if status = 429 && n < 5 then
          let* () = sleep_ok (int_of_float ((if retry <> 0. then retry else 2. ** float n) *. 1000.)) in
          attempt (n + 1)
        else fail ~retry status (Some summary)
      end in
  attempt 0

let rpc ?arg endpoint = call ?arg (api ()) endpoint Api.json

let random_bytes = Js_crypto.random_bytes

(* Log in, in a window (from a click: popups are allowed then) *)
let connect () : unit Fut.or_error =
  let verifier = base64url (random_bytes 48) in
  let* digest = Js_crypto.sha256 (Js.encode verifier) in
  let challenge = base64url (Tarray.of_buffer Tarray.Uint8 digest) in
  let state = base64url (random_bytes 16) in
  let url = Api.authorize_url (authorize ())
      [ "client_id", app_key (); "response_type", v "code"; "code_challenge", challenge;
        "code_challenge_method", v "S256"; "token_access_type", v "offline";
        "redirect_uri", redirect (); "state", state ] in
  let got, set = Fut.create () in
  let settled = ref false in
  let set x = if not !settled then begin settled := true; set x end in
  let close = Api.listen channel_name (fun r ->
      match r.state with
      | Some st when Js.Str.equal st state ->
        (match r.error with
         | Some err ->
           set (Error (Api.error 0 (Some (if Js.Str.equal err (v "access_denied") then v "access refused" else err))))
         | None -> set (Ok r.code))
      | _ -> ()) in
  if not (Api.open_window url ~name:"texpresso-dropbox" ~features:"popup,width=600,height=720") then begin
    close ();
    fail 0 (Some (v "the login window was blocked: allow popups for this site"))
  end else begin
    let* code = Fut.map (fun r -> close (); r) got in
    let* t = token_request [ "grant_type", v "authorization_code"; "code", code;
                             "code_verifier", verifier; "redirect_uri", redirect () ] in
    let* () = save_account (Some { access = t.access_token; expires = now () +. t.expires_in *. 1000.;
                                   refresh = t.refresh_token; name = None }) in
    let* () =
      Fut.map (fun _ -> Ok ())
        (guard (fun () ->
             let* me = rpc "users/get_current_account" in
             let name = Api.account_name me in
             save_account (match !account with Some (Some a) -> Some { a with name } | _ -> None))) in
    ok ()
  end

let connected () = let* a = load_account () in ok (Option.is_some a)

let account_name () =
  let* a = load_account () in
  ok (match a with Some { name = Some n; _ } when truthy n -> Some n | _ -> None)

let disconnect () =
  let* () =
    Fut.map (fun _ -> Ok ())
      (guard (fun () ->
           let* a = load_account () in
           if Option.is_some a then Fut.map (Result.map ignore) (rpc "auth/token/revoke") else ok ())) in
  save_account None

(* The folders in a folder ('' the top) *)
type folder = { name : Jstr.t; path : Jstr.t }

let folders path =
  let rec go acc (r : Api.listing) =
    let acc = List.fold_left (fun acc (e : Api.entry) ->
        if Js.Str.equal e.tag (v "folder") then { name = e.name; path = e.path_display } :: acc else acc) acc r.entries in
    if not r.has_more then ok (List.stable_sort (fun a b -> Js_more.locale_compare a.name b.name) (List.rev acc))
    else
      let* r = rpc ~arg:(Api.cursor r.cursor) "files/list_folder/continue" in
      go acc (Api.listing r) in
  let* r = rpc ~arg:(Api.list_folder ~path ~recursive:false ()) "files/list_folder" in
  go [] (Api.listing r)

let create_folder path =
  let* r = rpc ~arg:(Api.create_folder path) "files/create_folder_v2" in
  ok (Api.metadata_path r)

(* The files listed, by path_lower, in the order of a Map *)
type entry = { path : Jstr.t; rev : Jstr.t; size : float }

type state = {
  root : Jstr.t; (* '/Papers/draft' ('' the top of what the app sees) *)
  mutable cursor : Jstr.t option;
  files : (int * entry) Js.Tbl.t; (* path_lower → (its rank, entry) *)
  mutable next : int;
  mutable watching : int option;
}

let cursor s = match s.cursor with Some c when not (Jstr.is_empty c) -> Some c | _ -> None

let set_file s key e =
  let rank = match Js.Tbl.find_opt s.files key with Some (r, _) -> r | None -> s.next <- s.next + 1; s.next in
  Js.Tbl.replace s.files key (rank, e)

let files_in_order s =
  List.sort (fun (a, _) (b, _) -> Int.compare a b) (Js.Tbl.fold (fun _ x acc -> x :: acc) s.files []) |> List.map snd

let full s path = Jstr.concat [ s.root; v "/"; path ]
let relative s (entry : Api.entry) = Jstr.slice ~start:(Jstr.length s.root + 1) entry.path_display

let apply s (entries : Api.entry list) =
  let root_lower = Js.Str.lower s.root in
  List.iter (fun (e : Api.entry) ->
      let lower = e.path_lower in
      if not (Js.Str.equal lower root_lower) then begin
        if Js.Str.equal e.tag (v "file") then
          set_file s lower { path = relative s e; rev = e.rev; size = e.size }
        else if Js.Str.equal e.tag (v "deleted") then begin
          (* A file, or a folder and all under it *)
          Js.Tbl.remove s.files lower;
          let prefix = Jstr.append lower (v "/") in
          let under = Js.Tbl.fold (fun k _ acc -> if Jstr.starts_with ~prefix k then k :: acc else acc) s.files [] in
          List.iter (Js.Tbl.remove s.files) under
        end
      end)
    entries

let summary_matches re err = Js.test re (Api.error_summary_of err)
let reset_re = Js.re "reset"
let conflict_re = Js.re "conflict"
let not_found_re = Js.re {|path\/not_found|}

let list s : (Jstr.t * Sync.file) list Fut.or_error =
  let* r =
    match cursor s with
    | Some c ->
      Fut.bind (rpc ~arg:(Api.cursor (Some c)) "files/list_folder/continue") (function
          | Ok r -> ok (Some r)
          | Error err ->
            if not (summary_matches reset_re err) then Fut.return (Error err)
            else begin
              s.cursor <- None; (* too old: listed again *)
              ok None
            end)
    | None -> ok None in
  let* r =
    match r with
    | Some r -> ok r
    | None ->
      Js.Tbl.reset s.files;
      rpc ~arg:(Api.list_folder ~path:s.root ~recursive:true ~include_deleted:false ()) "files/list_folder" in
  let rec go r =
    let l = Api.listing r in
    apply s l.entries;
    s.cursor <- l.cursor;
    if not l.has_more then ok ()
    else
      let* r = rpc ~arg:(Api.cursor l.cursor) "files/list_folder/continue" in
      go r in
  let* () = go r in
  ok (List.filter_map (fun { path; rev; size } ->
      let parts = Jstr.cuts ~sep:(v "/") path in
      let dirs = List.filteri (fun i _ -> i < List.length parts - 1) parts in
      if List.exists Sync.ignored_dir dirs || Jstr.starts_with ~prefix:(v ".") (List.nth parts (List.length parts - 1)) then None
      else
        let read () =
          call ~arg:(Api.path (Jstr.append (v "rev:") rev)) (content ()) "files/download" Api.bytes in
        Some (path, { Sync.stamp = Untyped.string rev; size; read }))
      (files_in_order s))

let remote_state path =
  { root = path; cursor = None; files = Js.Tbl.create 64; next = 0; watching = None }

let watch_count = ref 0

let remote_of s : Sync.remote =
  { name = (fun () ->
        let parts = Jstr.cuts ~sep:(v "/") s.root in
        let last = List.nth parts (List.length parts - 1) in
        if Jstr.is_empty last then v "Dropbox" else last);
    where = (fun () -> Jstr.append (v "the Dropbox folder ") (if Jstr.is_empty s.root then v "/" else s.root));
    poll_ms = (fun () -> poll_ms);
    permitted = (fun prompt ->
        let* token = Fut.map (function Ok t -> Ok t | Error _ -> Ok None) (guard (fun () -> access_token ())) in
        if Option.is_some token then ok true
        else if not prompt then ok false
        else let* () = connect () in ok true);
    list = (fun () -> list s);
    write = (fun path data listed ->
        let update = match Option.map Untyped.value listed with
          | Some l when V.truthy l -> Some (V.to_jstr (V.get l "stamp"))
          | _ -> None in
        Fut.map (function
            | Ok meta -> Ok (Some (Untyped.string (Api.rev meta)))
            | Error err ->
              if is_status err [ 409 ] && summary_matches conflict_re err then Ok None
              else Error err)
          (guard (fun () ->
               call ~arg:(Api.upload ~path:(full s path) ~update) ~body:data (content ()) "files/upload" Api.json)));
    remove = (fun path known ->
        let known = Untyped.value known in
        let stamp = if V.is_none known then V.undefined else V.get known "stamp" in
        let arg = Api.delete ~path:(full s path) ~parent_rev:(if V.truthy stamp then Some (V.to_jstr stamp) else None) in
        Fut.map (function
            | Ok _ -> Ok ()
            (* Gone already, or changed there (the next pass brings it back) *)
            | Error err when is_status err [ 409 ] -> Ok ()
            | Error err -> Error err)
          (guard (fun () -> rpc ~arg "files/delete_v2")));
    failure = (fun err ->
        let err = Untyped.error err in
        let no_account = match !account with Some a -> Option.is_none a | None -> true in
        if is_status err [ 401 ] || (is_status err [ 400 ] && no_account) then Some "permission"
        else if is_status err [ 409 ] && summary_matches not_found_re err then Some "gone"
        else None);
    (* Long polls on the cursor while watched: f () at each change *)
    watch = Some (fun f ->
        incr watch_count;
        let token = !watch_count in
        s.watching <- Some token;
        let watched () = match s.watching with Some t -> t = token | None -> false in
        let rec loop () =
          if watched () then begin
            match cursor s with
            | None -> Fut.await (sleep 1000) loop
            | Some c ->
              let poll =
                guard (fun () ->
                    let* response = Api.post (Jstr.append (notify ()) (v "/2/files/list_folder/longpoll"))
                        ~headers:[ "Content-Type", v "application/json" ]
                        (Api.Text (Api.to_json (Api.longpoll ~cursor:c ~timeout:longpoll_s))) in
                    if not (Api.ok response) then fail (Api.status response) None
                    else
                      let* r = Api.json response in
                      if not (watched ()) then ok `Stop
                      else begin
                        let r = Api.changes r in
                        if r.changes then f ();
                        match r.backoff with
                        | Some backoff -> let* () = sleep_ok (int_of_float (backoff *. 1000.)) in ok `Go
                        | None when r.changes -> let* () = sleep_ok 500 in ok `Go (* the pass gets the new cursor *)
                        | None -> ok `Go
                      end) in
              Fut.await poll (function
                  | Ok `Stop -> ()
                  | Ok `Go -> loop ()
                  | Error _ -> Fut.await (sleep 30000) loop)
          end in
        loop ());
    unwatch = Some (fun () -> s.watching <- None) }

let remote path = remote_of (remote_state path)

(* The paths of a Dropbox folder that are synced (for the first link) *)
let dropbox_paths path =
  let r = remote path in
  let* files = r.list () in
  ok (Sync.synced_paths (List.map fst files))
