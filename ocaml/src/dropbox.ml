(* A folder of Dropbox a project is synced with, both ways: a remote of
   sync.ml, and the Dropbox account of this browser.

     if available () then ...                    (* an app key in config.js *)
     connect ()                                  (* from a click: a window to log in *)
     Sync.create project link (Dropbox.remote link) hooks
                                    (* link: { kind: 'dropbox', path, base, prefer } *)

   Login is OAuth 2 with PKCE: no secret, nothing on our server. The window
   logs in on dropbox.com, which sends it back to dropbox.html with a code;
   it passes the code on through a BroadcastChannel (the page is
   cross-origin isolated: the window loses its opener on the way). The
   tokens (an access token for 4 hours, a refresh token for good) are kept
   in this browser (the state store), for all its projects.

   A file's stamp is its revision (rev). The folder is listed once, then
   only its changes (a cursor); a long poll on the cursor says when it
   changes. A write replaces the revision listed only (otherwise: None, the
   next pass sees both changed), a deletion the revision synced.

   The answers of the API, the account (stored) and the errors (DropboxError:
   an Error with status, summary, retryAfter) are JavaScript values.

   (A port of ui/dropbox.js.) *)

open Brr

let v = Jstr.v
let guard = Sync.guard
let ( let* ) = Sync.( let* )
let ok = Sync.ok
let await_js = Sync.await_js

(* (config.js without the entry, older or written by hand, is fine) *)
let dropbox () = let d = Config.get "DROPBOX" in if Jv.is_none d then Jv.null else d
let setting k default = let d = dropbox () in
  let x = if Jv.is_null d then Jv.undefined else Jv.get d k in if Jv.is_none x then v default else Jv.to_jstr x
let api () = setting "api" "https://api.dropboxapi.com"
let content () = setting "content" "https://content.dropboxapi.com"
let notify () = setting "notify" "https://notify.dropboxapi.com"
let authorize () = setting "authorize" "https://www.dropbox.com/oauth2/authorize"
let redirect () = v (Js.url "dropbox.html")
let channel_name = "texpresso-dropbox"

let poll_ms = 60000. (* the long poll says sooner *)
let longpoll_s = 120

let available () = let d = dropbox () in not (Jv.is_null d) && Js.truthy (Jv.get d "appKey")
let app_key () = Jv.get (dropbox ()) "appKey"

(* new DropboxError(status, summary, retryAfter) *)
let error ?(retry = Jv.undefined) status summary =
  let text = if Js.truthy summary then Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| summary |])
    else Jstr.append (v "HTTP ") (Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| status |])) in
  let e = Jv.new' (Jv.get Jv.global "Error") [| Jv.of_jstr (Jstr.append (v "Dropbox: ") text) |] in
  Jv.set e "status" status;
  Jv.set e "summary" (if Jv.is_none summary then Jv.of_string "" else summary);
  Jv.set e "retryAfter" retry;
  e
let fail ?retry status summary = Fut.return (Error (Jv.to_error (error ?retry status summary)))

let sleep ms = let fut, set = Fut.create () in ignore (G.set_timeout ~ms (fun () -> set ())); fut
let sleep_ok ms = Fut.map (fun () -> Ok ()) (sleep ms)
let now () = Jv.to_float (Jv.call (Jv.get Jv.global "Date") "now" [||])
let text x = Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| x |])

let base64url (bytes : Tarray.uint8) =
  let b = Jv.to_jstr (Jv.apply (Jv.get Jv.global "btoa") [| Jv.of_jstr (Js.latin1 bytes) |]) in
  let b = Jstr.concat ~sep:(v "-") (Jstr.cuts ~sep:(v "+") b) in
  let b = Jstr.concat ~sep:(v "_") (Jstr.cuts ~sep:(v "/") b) in
  let n = ref (Jstr.length b) in
  while !n > 0 && Js.Str.code_at b (!n - 1) = Char.code '=' do decr n done;
  Jstr.slice ~stop:!n b

(* JSON in an HTTP header: ASCII only *)
let non_ascii = Js.re ~flags:"g" "[\\u007f-\\uffff]"
let header_json value =
  let json = Jv.call Dom.json "stringify" [| value |] in
  Jv.to_jstr (Jv.call json "replace" [| Regexp.to_jv non_ascii; Jv.callback ~arity:1 (fun c ->
      let code = Jv.to_int (Jv.call c "charCodeAt" [| Jv.of_int 0 |]) in
      Jv.of_string (Printf.sprintf "\\u%04x" code)) |])

let fetch url init = await_js (Jv.apply (Jv.get Jv.global "fetch") [| url; init |])

(* The account of this browser: { access, expires, refresh, name } (None:
   not loaded yet) *)
let account : Jv.t option ref = ref None
let refreshing : unit Fut.or_error option ref = ref None

let load_account () =
  match !account with
  | Some a -> ok a
  | None ->
    let* a = Project.state "dropbox" in
    account := Some (if Jv.is_none a then Jv.null else a);
    ok (Option.get !account)

let save_account value =
  account := Some value;
  Project.set_state "dropbox" value

let token_request params =
  let body = Jv.new' (Jv.get Jv.global "URLSearchParams")
      [| Jv.obj (Array.of_list (("client_id", app_key ()) :: params)) |] in
  let* response = fetch (Jv.of_jstr (Jstr.append (api ()) (v "/oauth2/token")))
      (Jv.obj [| "method", Jv.of_string "POST";
                 "headers", Jv.obj [| "Content-Type", Jv.of_string "application/x-www-form-urlencoded" |];
                 "body", body |]) in
  let* json = Fut.map (function Ok j -> Ok j | Error _ -> Ok (Jv.obj [||])) (guard (fun () -> await_js (Jv.call response "json" [||]))) in
  if not (Js.truthy (Jv.get response "ok")) then begin
    let d = Jv.get json "error_description" in
    fail (Jv.get response "status") (if Jv.is_none d then Jv.get json "error" else d)
  end else ok json

(* A valid access token, refreshed if needed (null: not connected) *)
let access_token ?(force = false) () : Jv.t Fut.or_error =
  let* acc = load_account () in
  if not (Js.truthy acc) then ok Jv.null
  else if not force && Jv.to_float (Jv.get acc "expires") > now () +. 60000. then ok (Jv.get acc "access")
  else begin
    let r = match !refreshing with
      | Some r -> r
      | None ->
        let fut, set = Fut.create () in
        refreshing := Some fut;
        let run =
          guard (fun () ->
              let* t = token_request [ "grant_type", Jv.of_string "refresh_token"; "refresh_token", Jv.get acc "refresh" ] in
              let expires = now () +. Jv.to_float (Jv.get t "expires_in") *. 1000. in
              save_account (Js.merge acc (Jv.obj [| "access", Jv.get t "access_token"; "expires", Jv.of_float expires |]))) in
        Fut.await run (function
            | Ok () -> refreshing := None; set (Ok ())
            | Error err ->
              (* The refresh token revoked (unlinked on dropbox.com): logged out *)
              let status = Jv.get (Jv.of_error err) "status" in
              let logout = Jv.strict_equal status (Jv.of_int 400) || Jv.strict_equal status (Jv.of_int 401) in
              let after = if logout then guard (fun () -> save_account Jv.null) else ok () in
              Fut.await after (fun r ->
                  refreshing := None;
                  set (match r with Ok () -> Error err | Error e -> Error e)));
        fut in
    let* () = r in
    ok (match !account with Some a when Js.truthy a -> let x = Jv.get a "access" in if Jv.is_none x then Jv.null else x
                          | _ -> Jv.null)
  end

(* A call to the API: rpc (JSON in and out), or content (arg in a header,
   bytes in or out). Token refused: refreshed once; too many requests:
   waited for. *)
let call ?arg ?body ?(json = true) host endpoint : Jv.t Fut.or_error =
  let rec attempt n =
    let* token = access_token ~force:(n = 1) () in
    if not (Js.truthy token) then fail (Jv.of_int 401) (Jv.of_string "not connected")
    else begin
      let headers = Jv.obj [| "Authorization", Jv.of_jstr (Jstr.append (v "Bearer ") (text token)) |] in
      let payload =
        if Jstr.equal host (content ()) then begin
          Jv.set headers "Dropbox-API-Arg" (Jv.of_jstr (header_json (Option.value arg ~default:Jv.null)));
          match body with
          | Some b when Js.truthy b -> Jv.set headers "Content-Type" (Jv.of_string "application/octet-stream"); b
          | _ -> Jv.undefined
        end else match arg with
          | Some a when not (Jv.is_undefined a) ->
            Jv.set headers "Content-Type" (Jv.of_string "application/json");
            Jv.call Dom.json "stringify" [| a |]
          | _ -> Jv.undefined in
      let* response = fetch (Jv.of_jstr (Jstr.concat [ host; v "/2/"; v endpoint ]))
          (Jv.obj [| "method", Jv.of_string "POST"; "headers", headers; "body", payload |]) in
      if Js.truthy (Jv.get response "ok") then
        if json then await_js (Jv.call response "json" [||])
        else
          let* buffer = await_js (Jv.call response "arrayBuffer" [||]) in
          ok (Jv.new' (Jv.get Jv.global "Uint8Array") [| buffer |])
      else begin
        let* body_text = await_js (Jv.call response "text" [||]) in
        let summary =
          try let s = Jv.get (Jv.call Dom.json "parse" [| body_text |]) "error_summary" in
            if Jv.is_none s then body_text else s
          with Jv.Error _ -> body_text in
        let retry = Jv.to_float (Jv.apply (Jv.get Jv.global "Number")
                                   [| Jv.call (Jv.get response "headers") "get" [| Jv.of_string "Retry-After" |] |]) in
        let retry = if Float.is_nan retry then 0. else retry in
        let status = Jv.to_int (Jv.get response "status") in
        (* Expired (or revoked: then the refresh fails too, and logs out) *)
        if status = 401 && n = 0 then attempt (n + 1)
        else if status = 429 && n < 5 then
          let* () = sleep_ok (int_of_float ((if retry <> 0. then retry else 2. ** float n) *. 1000.)) in
          attempt (n + 1)
        else fail ~retry:(Jv.of_float retry) (Jv.of_int status) summary
      end
    end in
  attempt 0

let rpc ?arg endpoint = call ?arg (api ()) endpoint

let random_bytes n = Tarray.of_jv (Jv.call (Jv.get Jv.global "crypto") "getRandomValues" [| Tarray.to_jv (Tarray.create Tarray.Uint8 n) |])

(* Log in, in a window (from a click: popups are allowed then) *)
let connect () : Jv.t Fut.or_error =
  let verifier = base64url (random_bytes 48) in
  let subtle = Jv.get (Jv.get Jv.global "crypto") "subtle" in
  let* digest = await_js (Jv.call subtle "digest" [| Jv.of_string "SHA-256"; Tarray.to_jv (Js.encode verifier) |]) in
  let challenge = base64url (Tarray.of_buffer Tarray.Uint8 (Tarray.Buffer.of_jv digest)) in
  let state = base64url (random_bytes 16) in
  let url = Jv.new' (Jv.get Jv.global "URL") [| Jv.of_jstr (authorize ()) |] in
  List.iter (fun (k, x) -> ignore (Jv.call (Jv.get url "searchParams") "set" [| Jv.of_string k; x |]))
    [ "client_id", app_key (); "response_type", Jv.of_string "code"; "code_challenge", Jv.of_jstr challenge;
      "code_challenge_method", Jv.of_string "S256"; "token_access_type", Jv.of_string "offline";
      "redirect_uri", Jv.of_jstr (redirect ()); "state", Jv.of_jstr state ];
  let channel = Jv.new' (Jv.get Jv.global "BroadcastChannel") [| Jv.of_string channel_name |] in
  let got, set = Fut.create () in
  let settled = ref false in
  let set x = if not !settled then begin settled := true; set x end in
  Jv.set channel "onmessage" (Jv.callback ~arity:1 (fun e ->
      let data = Jv.get e "data" in
      let st = if Jv.is_none data then Jv.undefined else Jv.get data "state" in
      if Jv.strict_equal st (Jv.of_jstr state) then begin
        let err = Jv.get data "error" in
        if Js.truthy err then
          set (Error (Jv.to_error (error (Jv.of_int 0)
                                     (if Jv.strict_equal err (Jv.of_string "access_denied") then Jv.of_string "access refused" else err))))
        else set (Ok (Jv.get data "code"))
      end;
      Jv.undefined));
  let popup = Jv.call Jv.global "open" [| url; Jv.of_string "texpresso-dropbox"; Jv.of_string "popup,width=600,height=720" |] in
  if not (Js.truthy popup) then begin
    ignore (Jv.call channel "close" [||]);
    fail (Jv.of_int 0) (Jv.of_string "the login window was blocked: allow popups for this site")
  end else begin
    let* code = Fut.map (fun r -> ignore (Jv.call channel "close" [||]); r) got in
    let* t = token_request [ "grant_type", Jv.of_string "authorization_code"; "code", code;
                             "code_verifier", Jv.of_jstr verifier; "redirect_uri", Jv.of_jstr (redirect ()) ] in
    let* () = save_account (Jv.obj [| "access", Jv.get t "access_token";
                                      "expires", Jv.of_float (now () +. Jv.to_float (Jv.get t "expires_in") *. 1000.);
                                      "refresh", Jv.get t "refresh_token"; "name", Jv.null |]) in
    let* () =
      Fut.map (fun _ -> Ok ())
        (guard (fun () ->
             let* me = rpc "users/get_current_account" in
             let email = Jv.get me "email" in
             let name =
               if not (Jv.is_none email) then email
               else
                 let n = Jv.get me "name" in
                 let d = if Jv.is_none n then Jv.undefined else Jv.get n "display_name" in
                 if Jv.is_none d then Jv.null else d in
             save_account (Js.merge (Option.value !account ~default:Jv.null) (Jv.obj [| "name", name |])))) in
    ok (Option.value !account ~default:Jv.undefined)
  end

let connected () = let* a = load_account () in ok (Js.truthy a)

let account_name () =
  let* a = load_account () in
  ok (if Js.truthy a then let n = Jv.get a "name" in if Jv.is_none n then Jv.null else n else Jv.null)

let disconnect () =
  let* () =
    Fut.map (fun _ -> Ok ())
      (guard (fun () ->
           let* a = load_account () in
           if Js.truthy a then Fut.map (Result.map ignore) (rpc "auth/token/revoke") else ok ())) in
  save_account Jv.null

(* The folders in a folder ('' the top): [{ name, path }] *)
let folders path =
  let out = Jv.Jarray.create 0 in
  let rec go r =
    List.iter (fun e ->
        if Jv.strict_equal (Jv.get e ".tag") (Jv.of_string "folder") then
          ignore (Jv.call out "push" [| Jv.obj [| "name", Jv.get e "name"; "path", Jv.get e "path_display" |] |]))
      (Jv.to_list Fun.id (Jv.get r "entries"));
    if not (Js.truthy (Jv.get r "has_more")) then
      ok (Jv.call out "sort" [| Jv.callback ~arity:2 (fun a b -> Jv.call (Jv.get a "name") "localeCompare" [| Jv.get b "name" |]) |])
    else
      let* r = rpc ~arg:(Jv.obj [| "cursor", Jv.get r "cursor" |]) "files/list_folder/continue" in
      go r in
  let* r = rpc ~arg:(Jv.obj [| "path", path; "recursive", Jv.false' |]) "files/list_folder" in
  go r

let create_folder path =
  let* r = rpc ~arg:(Jv.obj [| "path", path; "autorename", Jv.false' |]) "files/create_folder_v2" in
  ok (Jv.get (Jv.get r "metadata") "path_display")

(* The files listed, by path_lower, in the order of a Map *)
type entry = { path : Jstr.t; rev : Jv.t; size : float }

type state = {
  root : Jstr.t; (* '/Papers/draft' ('' the top of what the app sees) *)
  mutable cursor : Jv.t; (* null: none *)
  files : (int * entry) Js.Tbl.t; (* path_lower → (its rank, entry) *)
  mutable next : int;
  mutable watching : int option;
}

let set_file s key e =
  let rank = match Js.Tbl.find_opt s.files key with Some (r, _) -> r | None -> s.next <- s.next + 1; s.next in
  Js.Tbl.replace s.files key (rank, e)

let files_in_order s =
  List.sort (fun (a, _) (b, _) -> compare a b) (Js.Tbl.fold (fun _ x acc -> x :: acc) s.files []) |> List.map snd

let full s path = Jstr.concat [ s.root; v "/"; path ]
let relative s entry = Jstr.slice ~start:(Jstr.length s.root + 1) (Jv.to_jstr (Jv.get entry "path_display"))

let apply s entries =
  let root_lower = Js.Str.lower s.root in
  List.iter (fun e ->
      let lower = Jv.to_jstr (Jv.get e "path_lower") in
      if not (Jstr.equal lower root_lower) then begin
        let tag = Jv.get e ".tag" in
        if Jv.strict_equal tag (Jv.of_string "file") then
          set_file s lower { path = relative s e; rev = Jv.get e "rev"; size = Jv.to_float (Jv.get e "size") }
        else if Jv.strict_equal tag (Jv.of_string "deleted") then begin
          (* A file, or a folder and all under it *)
          Js.Tbl.remove s.files lower;
          let prefix = Jstr.append lower (v "/") in
          let under = Js.Tbl.fold (fun k _ acc -> if Jstr.starts_with ~prefix k then k :: acc else acc) s.files [] in
          List.iter (Js.Tbl.remove s.files) under
        end
      end)
    entries

let summary_matches re err =
  let s = if Jv.is_none err then Jv.undefined else Jv.get err "summary" in
  Js.test re (text s)
let reset_re = Js.re "reset"
let conflict_re = Js.re "conflict"
let not_found_re = Js.re {|path\/not_found|}

let list s : (Jstr.t * Sync.file) list Fut.or_error =
  let* r =
    if Js.truthy s.cursor then
      Fut.bind (rpc ~arg:(Jv.obj [| "cursor", s.cursor |]) "files/list_folder/continue") (function
          | Ok r -> ok r
          | Error err ->
            if not (summary_matches reset_re (Jv.of_error err)) then Fut.return (Error err)
            else begin
              s.cursor <- Jv.null; (* too old: listed again *)
              ok Jv.undefined
            end)
    else ok Jv.undefined in
  let* r =
    if Js.truthy s.cursor then ok r
    else begin
      Js.Tbl.reset s.files;
      rpc ~arg:(Jv.obj [| "path", Jv.of_jstr s.root; "recursive", Jv.true'; "include_deleted", Jv.false' |]) "files/list_folder"
    end in
  let rec go r =
    apply s (Jv.to_list Fun.id (Jv.get r "entries"));
    s.cursor <- Jv.get r "cursor";
    if not (Js.truthy (Jv.get r "has_more")) then ok ()
    else
      let* r = rpc ~arg:(Jv.obj [| "cursor", Jv.get r "cursor" |]) "files/list_folder/continue" in
      go r in
  let* () = go r in
  ok (List.filter_map (fun { path; rev; size } ->
      let parts = Jstr.cuts ~sep:(v "/") path in
      let dirs = List.filteri (fun i _ -> i < List.length parts - 1) parts in
      if List.exists Sync.ignored_dir dirs || Jstr.starts_with ~prefix:(v ".") (List.nth parts (List.length parts - 1)) then None
      else
        let read () =
          let* bytes = call ~json:false ~arg:(Jv.obj [| "path", Jv.of_jstr (Jstr.append (v "rev:") (text rev)) |])
              (content ()) "files/download" in
          ok (Tarray.of_jv bytes) in
        Some (path, { Sync.stamp = rev; size; read }))
      (files_in_order s))

let remote_state link =
  { root = Jv.to_jstr (Jv.get link "path"); cursor = Jv.null; files = Js.Tbl.create 64; next = 0; watching = None }

let watch_count = ref 0

let remote_of s : Sync.remote =
  { name = (fun () ->
        let parts = Jstr.cuts ~sep:(v "/") s.root in
        let last = List.nth parts (List.length parts - 1) in
        if Jstr.is_empty last then v "Dropbox" else last);
    where = (fun () -> Jstr.append (v "the Dropbox folder ") (if Jstr.is_empty s.root then v "/" else s.root));
    poll_ms = (fun () -> poll_ms);
    permitted = (fun prompt ->
        let* token = Fut.map (function Ok t -> Ok t | Error _ -> Ok Jv.null) (guard (fun () -> access_token ())) in
        if Js.truthy token then ok true
        else if not prompt then ok false
        else let* _ = connect () in ok true);
    list = (fun () -> list s);
    write = (fun path data listed ->
        let mode = match listed with
          | Some l when Js.truthy l -> Jv.obj [| ".tag", Jv.of_string "update"; "update", Jv.get l "stamp" |]
          | _ -> Jv.obj [| ".tag", Jv.of_string "add" |] in
        Fut.map (function
            | Ok meta -> Ok (Some (Jv.get meta "rev"))
            | Error err ->
              let e = Jv.of_error err in
              if Jv.strict_equal (Jv.get e "status") (Jv.of_int 409) && summary_matches conflict_re e then Ok None
              else Error err)
          (guard (fun () ->
               call ~arg:(Jv.obj [| "path", Jv.of_jstr (full s path); "autorename", Jv.false'; "mute", Jv.true';
                                   "strict_conflict", Jv.true'; "mode", mode |])
                 ~body:(Tarray.to_jv data) (content ()) "files/upload")));
    remove = (fun path known ->
        let stamp = if Jv.is_none known then Jv.undefined else Jv.get known "stamp" in
        let arg = Jv.obj (Array.append [| "path", Jv.of_jstr (full s path) |]
                            (if Js.truthy stamp then [| "parent_rev", stamp |] else [||])) in
        Fut.map (function
            | Ok _ -> Ok ()
            (* Gone already, or changed there (the next pass brings it back) *)
            | Error err when Jv.strict_equal (Jv.get (Jv.of_error err) "status") (Jv.of_int 409) -> Ok ()
            | Error err -> Error err)
          (guard (fun () -> rpc ~arg "files/delete_v2")));
    failure = (fun err ->
        let status = if Jv.is_none err then Jv.undefined else Jv.get err "status" in
        let no_account = match !account with Some a -> not (Js.truthy a) | None -> true in
        if Jv.strict_equal status (Jv.of_int 401) || (Jv.strict_equal status (Jv.of_int 400) && no_account) then Some "permission"
        else if Jv.strict_equal status (Jv.of_int 409) && summary_matches not_found_re err then Some "gone"
        else None);
    (* Long polls on the cursor while watched: f () at each change *)
    watch = Some (fun f ->
        incr watch_count;
        let token = !watch_count in
        s.watching <- Some token;
        let rec loop () =
          if s.watching = Some token then begin
            if not (Js.truthy s.cursor) then Fut.await (sleep 1000) loop
            else begin
              let poll =
                guard (fun () ->
                    let* response = fetch (Jv.of_jstr (Jstr.append (notify ()) (v "/2/files/list_folder/longpoll")))
                        (Jv.obj [| "method", Jv.of_string "POST"; "headers", Jv.obj [| "Content-Type", Jv.of_string "application/json" |];
                                   "body", Jv.call Dom.json "stringify" [| Jv.obj [| "cursor", s.cursor; "timeout", Jv.of_int longpoll_s |] |] |]) in
                    if not (Js.truthy (Jv.get response "ok")) then fail (Jv.get response "status") Jv.undefined
                    else
                      let* r = await_js (Jv.call response "json" [||]) in
                      if s.watching <> Some token then ok `Stop
                      else begin
                        if Js.truthy (Jv.get r "changes") then f ();
                        let backoff = Jv.get r "backoff" in
                        if Js.truthy backoff then let* () = sleep_ok (int_of_float (Jv.to_float backoff *. 1000.)) in ok `Go
                        else if Js.truthy (Jv.get r "changes") then let* () = sleep_ok 500 in ok `Go (* the pass gets the new cursor *)
                        else ok `Go
                      end) in
              Fut.await poll (function
                  | Ok `Stop -> ()
                  | Ok `Go -> loop ()
                  | Error _ -> Fut.await (sleep 30000) loop)
            end
          end in
        loop ());
    unwatch = Some (fun () -> s.watching <- None);
    js = Jv.undefined }

let remote link = remote_of (remote_state link)

(* The paths of a Dropbox folder that are synced (for the first link) *)
let dropbox_paths path =
  let r = remote (Jv.obj [| "path", path |]) in
  let* files = r.list () in
  ok (Sync.synced_paths (List.map fst files))

(* The remote as the class DropboxRemote of dropbox.js *)
let remote_js link =
  let s = remote_state link in
  let r = remote_of s in
  let promise ok f = Fut.to_promise ~ok (guard f) in
  let o = Jv.obj [|
      "pollMs", Jv.of_float poll_ms;
      "permitted", Jv.callback ~arity:1 (fun prompt -> promise Jv.of_bool (fun () -> r.permitted (Js.truthy prompt)));
      "list", Jv.callback ~arity:1 (fun _ ->
          promise (fun files ->
              let map = Jv.new' (Jv.get Jv.global "Map") [||] in
              List.iter (fun (path, (f : Sync.file)) ->
                  ignore (Jv.call map "set" [| Jv.of_jstr path; Jv.obj [|
                      "stamp", f.stamp; "size", Jv.of_float f.size;
                      "read", Jv.callback ~arity:1 (fun _ -> promise Tarray.to_jv f.read) |] |]))
                files;
              map)
            r.list);
      "write", Jv.callback ~arity:3 (fun path data listed ->
          promise (fun s -> Option.value s ~default:Jv.null)
            (fun () -> r.write (Jv.to_jstr path) (Tarray.of_jv data) (if Jv.is_none listed then None else Some listed)));
      "remove", Jv.callback ~arity:2 (fun path known -> promise (fun () -> Jv.undefined) (fun () -> r.remove (Jv.to_jstr path) known));
      "failure", Jv.callback ~arity:1 (fun err -> match r.failure err with Some f -> Jv.of_string f | None -> Jv.null);
      "watch", Jv.callback ~arity:1 (fun f -> Option.iter (fun w -> w (fun () -> ignore (Jv.apply f [||]))) r.watch; Jv.undefined);
      "unwatch", Jv.callback ~arity:1 (fun _ -> Option.iter (fun u -> u ()) r.unwatch; Jv.undefined);
    |] in
  let r = { r with js = o } in
  Jv.set o "_ml" (Jv.repr r);
  Js.getter o "root" (fun () -> Jv.of_jstr s.root);
  Js.getter o "cursor" (fun () -> s.cursor);
  Js.getter o "name" (fun () -> Jv.of_jstr (r.name ()));
  Js.getter o "where" (fun () -> Jv.of_jstr (r.where ()));
  o

let exports =
  let promise ok f = Fut.to_promise ~ok (guard f) in
  let id x = x in
  Jv.obj [|
    "dropboxAvailable", Jv.callback ~arity:1 (fun _ -> Jv.of_bool (available ()));
    "DropboxError", Jv.callback ~arity:3 (fun status summary retry -> error ~retry status summary);
    "Dropbox", Jv.obj [|
      "connected", Jv.callback ~arity:1 (fun _ -> promise Jv.of_bool connected);
      "accountName", Jv.callback ~arity:1 (fun _ -> promise id account_name);
      "connect", Jv.callback ~arity:1 (fun _ -> promise id connect);
      "disconnect", Jv.callback ~arity:1 (fun _ -> promise (fun () -> Jv.undefined) disconnect);
      "folders", Jv.callback ~arity:1 (fun path -> promise id (fun () -> folders path));
      "createFolder", Jv.callback ~arity:1 (fun path -> promise id (fun () -> create_folder path));
    |];
    "dropboxPaths", Jv.callback ~arity:1 (fun path -> promise (Jv.of_list Jv.of_jstr) (fun () -> dropbox_paths path));
    "DropboxRemote", Jv.callback ~arity:1 remote_js;
  |]
