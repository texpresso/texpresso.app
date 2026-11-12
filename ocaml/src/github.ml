(*   connect token                     (* a personal access token *)
     let repo = Github.make project link hooks
     changes repo                      (* [{ path, kind: 'added' | 'modified' | 'deleted' }] *)
     behind repo                       (* the branch moved since the last pull or commit *)
     pull repo                         (* { applied, removed, conflicts } *)
     commit repo message               (* { sha, files, pulled } *)

   GitHub's OAuth needs a secret, and its token exchange has no CORS (a
   server): the account is a personal access token.

   (A port of ui/github.js.) *)

open Brr

module J = Json_value
let ( |? ) = J.( |? )
module Fetch = Brr_io.Fetch

let v = Jstr.v
let guard = Sync.guard
let ( let* ) = Sync.( let* )
let ok = Sync.ok

let trailing_slashes = Js.re {|\/+$|}
let api () =
  let g = J.of_json (Config.get "GITHUB") in
  Js.replace trailing_slashes ~by:"" (if J.is_none g then v "https://api.github.com" else J.as_jstr g)
let max_size = 50. *. 1024. *. 1024. (* larger files of the repository are left out *)

(* new GitHubError(status, message) *)
let error status message =
  let m = if J.truthy message then J.text message else Jstr.append (v "HTTP ") (v (string_of_int status)) in
  Js_error.v ~status (Jstr.append (v "GitHub: ") m)
let fail status message = Fut.return (Error (error status message))

let hex (bytes : Tarray.uint8) =
  Jstr.concat (List.init (Tarray.length bytes) (fun i -> v (Printf.sprintf "%02x" (Js.byte bytes i))))

let enc_path path =
  Jstr.concat ~sep:(v "/")
    (List.map (fun p -> match Uri.encode_component p with Ok e -> e | Error e -> Js_error.raise e)
       (Jstr.cuts ~sep:(v "/") path))

(* The git blob SHA-1 of bytes (what the repository names them by) *)
let shas : (Tarray.uint8, Jstr.t) Weak_map.t Lazy.t = lazy (Weak_map.create ())
let blob_sha (bytes : Tarray.uint8) : Jstr.t Fut.or_error =
  let shas = Lazy.force shas in
  match Weak_map.find_opt shas bytes with
  | Some sha when not (Jstr.is_empty sha) -> ok sha
  | _ ->
    let head = Js.encode (Jstr.concat [ v "blob "; v (string_of_int (Tarray.length bytes)); v "\000" ]) in
    let all = Tarray.create Tarray.Uint8 (Tarray.length head + Tarray.length bytes) in
    Tarray.set_tarray all ~dst:0 head;
    Tarray.set_tarray all ~dst:(Tarray.length head) bytes;
    let* digest = guard (fun () ->
        Brr_webcrypto.(Subtle_crypto.digest (Crypto.subtle Crypto.crypto) (Crypto_algo.v (v "SHA-1")) all)) in
    let sha = hex (Tarray.of_buffer Tarray.Uint8 digest) in
    Weak_map.replace shas bytes sha;
    ok sha

(* The account of this browser (None: none; not loaded yet: None in the
   ref) *)
type account = { token : Jstr.t; login : J.t }
let account : account option option ref = ref None
let load_account () =
  match !account with
  | Some a -> ok a
  | None ->
    let* a = Project.state "github" in
    let a = match a with Some a -> Untyped.json a | None -> J.null in
    let a = if J.truthy a then Some { token = J.text (J.get a "token" |? J.of_string ""); login = J.get a "login" }
      else None in
    account := Some a;
    ok a
let save_account value =
  account := Some value;
  Project.set_state "github"
    (match value with
     | Some a -> Some (Untyped.of_json (J.obj [ "token", J.of_jstr a.token; "login", a.login ]))
     | None -> None)

let not_accessible = Js.re ~flags:"i" "not accessible by (personal access|integration)"

(* A request to the API, its answer if ok given to k. Not cached: the
   browser asks again with the ETag, an answer 304 is free. *)
let request ?(meth = "GET") ?body ?(raw = false) ?token path (k : Fetch.Response.t -> 'a Fut.or_error) : 'a Fut.or_error =
  let* token = match token with
    | Some t -> ok t
    | None -> let* a = load_account () in ok (match a with Some a -> a.token | None -> Jstr.empty) in
  if Jstr.is_empty token then fail 401 (J.of_string "not connected")
  else begin
    let headers = [ "Authorization", Jstr.to_string (Jstr.append (v "Bearer ") token);
                    "Accept", (if raw then "application/vnd.github.raw+json" else "application/vnd.github+json") ]
                  @ (if Option.is_some body then [ "Content-Type", "application/json" ] else []) in
    let* response = Http.fetch ~meth ~headers ~cache:"no-cache" ?body:(Option.map J.stringify body)
        (Jstr.append (api ()) path) in
    let status = Fetch.Response.status response in
    if Fetch.Response.ok response then k response
    else begin
      let* body_text = Fetch.Body.text (Fetch.Response.as_body response) in
      let message =
        match Js_error.catch (fun () ->
            match J.parse body_text with
            | None -> J.of_jstr body_text
            | Some j -> let m = J.get j "message" in if J.is_none m then J.of_jstr body_text else m) with
        | Ok m -> m
        | Error _ -> J.of_jstr body_text in
      (* A fine-grained token without the permission it needs *)
      let message =
        if status = 403 && Js.test not_accessible (J.text message) then
          J.of_string "the token lacks the permission Contents: Read and write on this repository \
                       (to add in the token's settings on GitHub: Permissions, Contents)"
        else message in
      fail status message
    end
  end

(* A call to the API: JSON in and out *)
let call ?meth ?body ?token path : J.t Fut.or_error =
  request ?meth ?body ?token path (fun response ->
      if Fetch.Response.status response = 204 then ok J.null else Http.json response)

(* Checked (its user), then kept *)
let connect token =
  let* user = call ~token (v "/user") in
  let login = J.get user "login" in
  let* () = save_account (Some { token; login }) in
  ok (J.as_jstr login)

let connected () = let* a = load_account () in ok (Option.is_some a)
let login () =
  let* a = load_account () in
  ok (match a with Some { login; _ } when not (J.is_none login) -> Some (J.as_jstr login) | _ -> None)
let disconnect () = save_account None

let repos_path name = Jstr.append (v "/repos/") (enc_path name)

type repo = { name : Jstr.t; branch : Jstr.t }

(* The repositories the token reaches, last pushed first *)
let repos () =
  let* list = call (v "/user/repos?per_page=100&sort=pushed") in
  ok (List.map (fun r -> { name = J.as_jstr (J.get r "full_name"); branch = J.as_jstr (J.get r "default_branch") })
        (J.to_list list))

type repo_info = { full_name : Jstr.t; default_branch : Jstr.t; push : bool }

let repo_info name =
  let* r = call (repos_path name) in
  let permissions = J.get r "permissions" in
  let push = J.field permissions "push" in
  ok { full_name = J.as_jstr (J.get r "full_name"); default_branch = J.as_jstr (J.get r "default_branch");
       push = not (J.equal push (J.of_bool false)) }

let branches name =
  let* list = call (Jstr.append (repos_path name) (v "/branches?per_page=100")) in
  ok (List.map (fun b -> J.as_jstr (J.get b "name")) (J.to_list list))

(* A new branch, at the commit sha *)
let create_branch name branch sha =
  let* _ = call ~meth:"POST" ~body:(J.obj [ "ref", J.of_jstr (Jstr.append (v "refs/heads/") branch); "sha", J.of_jstr sha ])
      (Jstr.append (repos_path name) (v "/git/refs")) in
  ok ()

(* The commit at the head of a branch, or None (no such branch; an empty
   repository) *)
let head name branch : Jstr.t option Fut.or_error =
  Fut.map (function
      | Ok r -> Ok (Some (J.as_jstr (J.get (J.get r "object") "sha")))
      | Error err ->
        (match Js_error.status err with
         | Some (404 | 409) -> Ok None
         | _ -> Error err))
    (guard (fun () -> call (Jstr.concat [ repos_path name; v "/git/ref/heads/"; enc_path branch ])))

(* A repository of a project *)

(* The link, as stored: base, path → { sha, mode? } (an object, kept as
   such: its keys in their order) *)
type link = {
  repo : Jstr.t;
  branch : Jstr.t;
  dir : J.t;
  mutable head : Jstr.t option;
  mutable tree : Jstr.t option;
  mutable base : J.t;
  prefer : J.t;
}

let link_of_json j =
  let opt k = let x = J.get j k in if J.is_none x then None else Some (J.as_jstr x) in
  { repo = J.text (J.get j "repo"); branch = J.text (J.get j "branch"); dir = J.get j "dir";
    head = opt "head"; tree = opt "tree"; base = J.get j "base"; prefer = J.get j "prefer" }

let link_to_json l =
  let opt = function Some s -> J.of_jstr s | None -> J.null in
  J.obj ([ "repo", J.of_jstr l.repo; "branch", J.of_jstr l.branch; "dir", l.dir; "head", opt l.head;
           "tree", opt l.tree; "base", l.base ]
         @ if J.is_undefined l.prefer then [] else [ "prefer", l.prefer ])

type t = {
  project : Project.t;
  link : link;
  hooks : Sync.hooks;
  r : Jstr.t;
}

let dir t = let d = t.link.dir in if J.truthy d then Some (J.text d) else None

let name t = Jstr.append t.link.repo (match dir t with Some d -> Jstr.append (v "/") d | None -> Jstr.empty)
let where t = Jstr.concat [ name t; v " ("; t.link.branch; v ")" ]

let save t = Project.set_state ("github:" ^ Jstr.to_string t.project.Project.id) (Some (Untyped.of_json (link_to_json t.link)))

let to_repo t path = match dir t with Some d -> Jstr.concat [ d; v "/"; path ] | None -> path

let make project link hooks =
  let link = link_of_json (J.of_json link) in
  { project; link; hooks; r = repos_path link.repo }

type entry = { sha : Jstr.t; mode : Jstr.t }

(* The files of a commit under dir, synced: tree, and (path, { sha, mode })
   in the order of the tree *)
let list t commit =
  let* c = call (Jstr.concat [ t.r; v "/git/commits/"; commit ]) in
  let* tree = call (Jstr.concat [ t.r; v "/git/trees/"; J.text (J.get (J.get c "tree") "sha"); v "?recursive=1" ]) in
  if J.truthy (J.get tree "truncated") then fail 0 (J.of_string "the repository has too many files")
  else begin
    let prefix = match dir t with Some d -> Jstr.append d (v "/") | None -> Jstr.empty in
    let all = List.filter_map (fun e ->
        let path = J.as_jstr (J.get e "path") and size = J.get e "size" in
        if J.equal_jstr (J.get e "type") (v "blob") && not (J.equal_jstr (J.get e "mode") (v "120000"))
           && Jstr.starts_with ~prefix path && not (J.is_number size && J.as_float size > max_size)
        then Some (Jstr.slice ~start:(Jstr.length prefix) path,
                   { sha = J.as_jstr (J.get e "sha"); mode = J.as_jstr (J.get e "mode") })
        else None)
        (J.to_list (J.get tree "tree")) in
    (* (a Map: a path given twice keeps its first place, its last value) *)
    let tbl = Js.Tbl.create 64 in
    List.iter (fun (p, e) -> Js.Tbl.replace tbl p e) all;
    let seen = Js.Tbl.create 64 in
    let unique = List.filter (fun (p, _) -> if Js.Tbl.mem seen p then false else (Js.Tbl.replace seen p (); true)) all in
    let synced = Sync.synced_paths (List.map fst unique) in
    ok (J.as_jstr (J.get tree "sha"), List.map (fun p -> p, Js.Tbl.find tbl p) synced)
  end

let blob t sha =
  request ~raw:true (Jstr.concat [ t.r; v "/git/blobs/"; sha ]) (fun response ->
      let* buffer = Fetch.Body.array_buffer (Fetch.Response.as_body response) in
      ok (Tarray.of_buffer Tarray.Uint8 buffer))

let repo_head t = head t.link.repo t.link.branch

let gone t = fail 404 (J.of_jstr (Jstr.concat [ v "the branch "; t.link.branch; v " is gone" ]))

let same_head h (l : Jstr.t option) = Option.equal Js.Str.equal h l

let behind t =
  let* h = repo_head t in
  if Option.is_none h && Option.is_some t.link.head then gone t
  else ok (not (same_head h t.link.head))

(* The project's files that are synced: (path, bytes) *)
let local t =
  t.hooks.before ();
  List.map (fun p -> p, Option.get (Project.file t.project p)) (Sync.synced_paths (Project.keys t.project))

(* The order of < on strings of JavaScript (UTF-16 units) *)
let js_compare a b =
  let la = Js.Str.length a and lb = Js.Str.length b in
  let rec go i =
    if i = la || i = lb then compare la lb
    else let c = compare (Js.Str.code_at a i) (Js.Str.code_at b i) in if c <> 0 then c else go (i + 1) in
  go 0

type change = { path : Jstr.t; kind : string; data : Tarray.uint8 option }

(* The base: path → { sha, mode? } *)
let base t = t.link.base
let known_sha known = J.get known "sha"

let changes t =
  let local = local t and base = base t in
  let rec go acc = function
    | [] -> ok (List.rev acc)
    | (path, data) :: rest ->
      let known = J.get' base path in
      if not (J.truthy known) then go ({ path; kind = "added"; data = Some data } :: acc) rest
      else
        let* sha = blob_sha data in
        if not (J.equal_jstr (known_sha known) sha) then go ({ path; kind = "modified"; data = Some data } :: acc) rest
        else go acc rest in
  let* out = go [] local in
  let here = Js.Tbl.create 64 in
  List.iter (fun (p, _) -> Js.Tbl.replace here p ()) local;
  let deleted = List.filter_map (fun path ->
      if Js.Tbl.mem here path then None else Some { path; kind = "deleted"; data = None })
      (J.keys base) in
  ok (List.stable_sort (fun a b -> js_compare a.path b.path) (out @ deleted))

type pulled = { applied : int; removed : int; conflicts : int }

let pull t : pulled Fut.or_error =
  let* head = repo_head t in
  let link = t.link in
  if Option.is_none head && Option.is_some link.head then gone t
  else if same_head head link.head then ok { applied = 0; removed = 0; conflicts = 0 }
  else begin
    let head = Option.get head in
    let* tree, there = list t head in
    let base = base t and first = Option.is_none link.head and here = local t in
    let entry_of f =
      J.obj ([ "sha", J.of_jstr f.sha ] @ (if not (Js.Str.equal f.mode (v "100644")) then [ "mode", J.of_jstr f.mode ] else [])) in
    let table l = let t = Js.Tbl.create 64 in List.iter (fun (p, x) -> Js.Tbl.replace t p x) l; t in
    let there_tbl = table there and here_tbl = table here in
    let there_of = Js.Tbl.find_opt there_tbl and here_of = Js.Tbl.find_opt here_tbl in
    (* What to do: (path, file or None (removed), the project's bytes
       expected, a conflict copy?) *)
    let next = J.assign [ base; J.obj [] ] in
    let conflicts = ref 0 in
    let paths =
      let seen = Js.Tbl.create 64 in
      List.filter (fun p -> if Js.Tbl.mem seen p then false else (Js.Tbl.replace seen p (); true))
        (List.map fst there @ J.keys base) in
    let rec each acc = function
      | [] -> ok (List.rev acc)
      | path :: rest ->
        let known = J.get' base path and file = there_of path and app = here_of path in
        let unchanged = match file with
          | Some f -> J.truthy known && J.equal_jstr (known_sha known) f.sha
          | None -> not (J.truthy known) in
        if unchanged then each acc rest (* unchanged there *)
        else begin
          let* app_sha = match app with Some a -> let* s = blob_sha a in ok (Some s) | None -> ok None in
          let file_sha = match file with Some f -> Some f.sha | None -> None in
          if Option.equal Js.Str.equal app_sha file_sha then begin
            (* the same on both sides *)
            (match file with Some f -> J.set' next path (entry_of f) | None -> J.delete next path);
            each acc rest
          end else begin
            let app_changed =
              if J.truthy known then
                not (match app_sha with Some s -> J.equal_jstr (known_sha known) s | None -> J.equal (known_sha known) J.null)
              else Option.is_some app in
            let acc = match file, app with
              | _ when not app_changed -> (path, file, app, false) :: acc (* changed there only *)
              | None, _ -> J.delete next path; acc (* deleted there, edited here: kept *)
              | Some _, None -> (path, file, None, false) :: acc (* deleted here, edited there: kept *)
              | Some f, Some _ when first && J.equal_jstr link.prefer (v "project") ->
                J.set' next path (entry_of f); acc (* kept: a change to commit *)
              | Some _, Some _ -> if not first then incr conflicts; (path, file, app, not first) :: acc in
            each acc rest
          end
        end in
    let* ops = each [] paths in
    (* (the blobs asked for at once) *)
    let requests = List.map (fun (_, file, _, _) ->
        match file with Some f -> Some (guard (fun () -> blob t f.sha)) | None -> None) ops in
    let rec fetched acc = function
      | [] -> ok (List.rev acc)
      | None :: rest -> fetched (None :: acc) rest
      | Some r :: rest -> let* b = r in fetched (Some b :: acc) rest in
    let* fetched = fetched [] requests in
    (* Into the project, unless edited meanwhile (then: left for the next
       pull, its base as it was): checked and applied at once *)
    let now = table (local t) in
    let entries = ref [] and removed = ref [] in
    List.iter2 (fun (path, file, app, copy) bytes ->
        let current = Js.Tbl.find_opt now path in
        if not (Sync.same_bytes current app) then begin
          let b = J.get' base path in
          if J.truthy b then J.set' next path b else J.delete next path;
          if copy then decr conflicts
        end else match file with
          | Some f ->
            entries := (path, Option.get bytes) :: !entries;
            J.set' next path (entry_of f);
            if copy then entries := (Sync.conflict_name path, Option.get app) :: !entries
          | None ->
            if Option.is_some app then removed := path :: !removed;
            J.delete next path)
      ops fetched;
    let entries = List.rev !entries and removed = List.rev !removed in
    if not (List.is_empty entries) then t.hooks.apply entries;
    if not (List.is_empty removed) then t.hooks.remove_paths removed;
    (* The files written before the base that says so (a reload in between:
       they would look changed here, and a commit undo the pull) *)
    let* () = Project.flush t.project in
    link.head <- Some head; link.tree <- Some tree; link.base <- next;
    let* () = save t in
    ok { applied = List.length entries; removed = List.length removed; conflicts = !conflicts }
  end

(* The project's changes as one commit on the branch (pulled first if it
   moved; a conflict then: no commit): sha (or None), files, pulled *)
let commit t message : (Jstr.t option * int * pulled option) Fut.or_error =
  let link = t.link in
  let rec attempt n pulled =
    let* head = repo_head t in
    if Option.is_none head && Option.is_some link.head then gone t
    else begin
      let* head, pulled, stop =
        if not (same_head head link.head) then
          let* p = pull t in
          if p.conflicts <> 0 then ok (head, Some p, true) else ok (link.head, Some p, false)
        else ok (head, pulled, false) in
      if stop then ok (None, 0, pulled)
      else
        let* changes = changes t in
        if List.is_empty changes then ok (None, 0, pulled)
        else begin
          let base = J.assign [ base t; J.obj [] ] in
          (* An empty repository: the API makes no commit there but through
             a file's contents; then all of them in one root commit instead *)
          let* head, tree, parents, force, rest =
            match head with
            | Some head -> ok (head, link.tree, [ head ], false, changes)
            | None ->
              let one = List.hd changes in
              let* put = call ~meth:"PUT"
                  ~body:(J.obj [ "message", J.of_jstr message; "content", J.of_jstr (Base64_bytes.encode (Option.get one.data));
                                 "branch", J.of_jstr link.branch ])
                  (Jstr.concat [ t.r; v "/contents/"; enc_path (to_repo t one.path) ]) in
              J.set' base one.path (J.obj [ "sha", J.get (J.get put "content") "sha" ]);
              let c = J.get put "commit" in
              ok (J.as_jstr (J.get c "sha"), Some (J.as_jstr (J.get (J.get c "tree") "sha")), [], true, List.tl changes) in
          let* result =
            if List.is_empty rest then ok (`Done head)
            else begin
              let rec entries acc = function
                | [] -> ok (List.rev acc)
                | c :: more ->
                  let known = J.get' base c.path in
                  let mode = let m = J.field known "mode" in if J.is_none m then J.of_string "100644" else m in
                  if String.equal c.kind "deleted" then begin
                    J.delete base c.path;
                    entries (J.obj [ "path", J.of_jstr (to_repo t c.path); "mode", mode; "type", J.of_string "blob";
                                     "sha", J.null ] :: acc) more
                  end else begin
                    let* b = call ~meth:"POST"
                        ~body:(J.obj [ "content", J.of_jstr (Base64_bytes.encode (Option.get c.data));
                                       "encoding", J.of_string "base64" ])
                        (Jstr.append t.r (v "/git/blobs")) in
                    let sha = J.get b "sha" in
                    J.set' base c.path
                      (J.obj ([ "sha", sha ] @ (if not (J.equal_jstr mode (v "100644")) then [ "mode", mode ] else [])));
                    entries (J.obj [ "path", J.of_jstr (to_repo t c.path); "mode", mode; "type", J.of_string "blob";
                                     "sha", sha ] :: acc) more
                  end in
              let* entries = entries [] rest in
              let opt = function Some s -> J.of_jstr s | None -> J.null in
              let* made = call ~meth:"POST" ~body:(J.obj [ "base_tree", opt tree; "tree", J.array entries ])
                  (Jstr.append t.r (v "/git/trees")) in
              let tree = J.as_jstr (J.get made "sha") in
              let* c = call ~meth:"POST"
                  ~body:(J.obj [ "message", J.of_jstr message; "tree", J.of_jstr tree;
                                 "parents", J.array (List.map J.of_jstr parents) ])
                  (Jstr.append t.r (v "/git/commits")) in
              let sha = J.as_jstr (J.get c "sha") in
              Fut.map (function
                  | Ok _ -> Ok (`Moved (sha, Some tree))
                  | Error err ->
                    (* Moved meanwhile: pulled, and again *)
                    (match Js_error.status err with
                     | Some 422 when not force && n < 2 -> Ok `Again
                     | _ -> Error err))
                (guard (fun () ->
                     call ~meth:"PATCH" ~body:(J.obj [ "sha", J.of_jstr sha; "force", J.of_bool force ])
                       (Jstr.concat [ t.r; v "/git/refs/heads/"; enc_path link.branch ])))
            end in
          let finish head tree =
            link.head <- Some head; link.tree <- tree; link.base <- base;
            let* () = save t in
            ok (Some head, List.length changes, pulled) in
          match result with
          | `Again -> attempt (n + 1) pulled
          | `Done head -> finish head tree
          | `Moved (head, tree) -> finish head tree
        end
    end in
  attempt 0 None
