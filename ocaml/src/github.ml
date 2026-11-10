(* A project committed to a GitHub repository and pulled from it, on demand
   (not as it changes, like sync.ml: a commit is a step of its own), and
   the GitHub account of this browser.

     connect token                     (* a personal access token *)
     let repo = Github.repo project link hooks
     changes repo                      (* [{ path, kind: 'added' | 'modified' | 'deleted' }] *)
     behind repo                       (* the branch moved since the last pull or commit *)
     pull repo                         (* { applied, removed, conflicts } *)
     commit repo message               (* { sha, files, pulled } *)

   link: { repo: 'owner/name', branch, dir, head, tree, base, prefer }, kept
   with the project (Project.set_state ('github:' ^ id)). dir: the folder of
   the repository the project is ('' for all of it). head: the commit last
   pulled or made (null before the first), tree its tree. base: path (in
   the project) → { sha, mode? } of the files of head, sha their git blob
   SHA-1: computed here for the project's files too, a file has changed
   when its sha has.

   A pull takes what changed in the repository since head; a file changed
   on both sides, the repository's (the project's saved next to it as
   NAME.conflict.EXT, in the project only); on the first pull, link.prefer
   ('folder' or 'project') decides, with no copy. A commit sends what
   changed in the project as one commit, after a pull if the branch moved
   (with a conflict: no commit, to resolve first).

   Access is a personal access token (fine-grained: Contents read and
   write, on the repositories of the projects), kept in this browser (the
   state store), for all its projects: GitHub's OAuth needs a secret, and
   its token exchange has no CORS: a server.

   Hooks, from the page (as those of sync.ml): before, apply, remove.

   The link (stored), the answers of the API and the errors (GitHubError:
   an Error with status) are JavaScript values.

   (A port of ui/github.js.) *)

open Brr

let v = Jstr.v
let guard = Sync.guard
let ( let* ) = Sync.( let* )
let ok = Sync.ok
let await_js = Sync.await_js

let trailing_slashes = Js.re {|\/+$|}
let api () =
  let g = Config.get "GITHUB" in
  Js.replace trailing_slashes ~by:"" (if Jv.is_none g then v "https://api.github.com" else Jv.to_jstr g)
let max_size = 50. *. 1024. *. 1024. (* larger files of the repository are left out *)

let available () = not (Jv.is_null (Config.get "GITHUB"))

let text x = Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| x |])

(* new GitHubError(status, message) *)
let error status message =
  let m = if Js.truthy message then text message else Jstr.append (v "HTTP ") (text status) in
  let e = Jv.new' (Jv.get Jv.global "Error") [| Jv.of_jstr (Jstr.append (v "GitHub: ") m) |] in
  Jv.set e "status" status;
  e
let fail status message = Fut.return (Error (Jv.to_error (error (Jv.of_int status) message)))

let hex (bytes : Tarray.uint8) =
  Jstr.concat (List.init (Tarray.length bytes) (fun i -> v (Printf.sprintf "%02x" (Js.byte bytes i))))

let to_base64 (bytes : Tarray.uint8) =
  let b = Tarray.to_jv bytes in
  if Js.truthy (Jv.get b "toBase64") then Jv.to_jstr (Jv.call b "toBase64" [||])
  else begin
    let n = Tarray.length bytes and parts = ref [] and i = ref 0 in
    while !i < n do
      parts := Js.latin1 (Tarray.sub ~start:!i ~stop:(min n (!i + 0x8000)) bytes) :: !parts;
      i := !i + 0x8000
    done;
    Jv.to_jstr (Jv.apply (Jv.get Jv.global "btoa") [| Jv.of_jstr (Jstr.concat (List.rev !parts)) |])
  end

let enc_path path =
  Jstr.concat ~sep:(v "/")
    (List.map (fun p -> Jv.to_jstr (Jv.apply (Jv.get Jv.global "encodeURIComponent") [| Jv.of_jstr p |]))
       (Jstr.cuts ~sep:(v "/") path))

(* The git blob SHA-1 of bytes (what the repository names them by) *)
let shas = lazy (Jv.new' (Jv.get Jv.global "WeakMap") [||])
let blob_sha (bytes : Tarray.uint8) : Jstr.t Fut.or_error =
  let shas = Lazy.force shas in
  let sha = Jv.call shas "get" [| Tarray.to_jv bytes |] in
  if Js.truthy sha then ok (Jv.to_jstr sha)
  else begin
    let head = Js.encode (Jstr.concat [ v "blob "; v (string_of_int (Tarray.length bytes)); v "\000" ]) in
    let all = Tarray.create Tarray.Uint8 (Tarray.length head + Tarray.length bytes) in
    Tarray.set_tarray all ~dst:0 head;
    Tarray.set_tarray all ~dst:(Tarray.length head) bytes;
    let subtle = Jv.get (Jv.get Jv.global "crypto") "subtle" in
    let* digest = await_js (Jv.call subtle "digest" [| Jv.of_string "SHA-1"; Tarray.to_jv all |]) in
    let sha = hex (Tarray.of_buffer Tarray.Uint8 (Tarray.Buffer.of_jv digest)) in
    ignore (Jv.call shas "set" [| Tarray.to_jv bytes; Jv.of_jstr sha |]);
    ok sha
  end

(* The account of this browser: { token, login } (None: not loaded yet) *)
let account : Jv.t option ref = ref None
let load_account () =
  match !account with
  | Some a -> ok a
  | None ->
    let* a = Project.state "github" in
    account := Some (if Jv.is_none a then Jv.null else a);
    ok (Option.get !account)
let save_account value =
  account := Some value;
  Project.set_state "github" value

let not_accessible = Js.re ~flags:"i" "not accessible by (personal access|integration)"

(* A call to the API: JSON in and out, or the bytes of a blob (raw). Not
   cached: the browser asks again with the ETag, an answer 304 is free. *)
let call ?(meth = "GET") ?body ?(raw = false) ?token path : Jv.t Fut.or_error =
  let* token = match token with
    | Some t when not (Jv.is_none t) -> ok t
    | _ -> let* a = load_account () in ok (if Js.truthy a then Jv.get a "token" else Jv.undefined) in
  if not (Js.truthy token) then fail 401 (Jv.of_string "not connected")
  else begin
    let headers = Jv.obj [| "Authorization", Jv.of_jstr (Jstr.append (v "Bearer ") (text token));
                            "Accept", Jv.of_string (if raw then "application/vnd.github.raw+json" else "application/vnd.github+json") |] in
    if body <> None then Jv.set headers "Content-Type" (Jv.of_string "application/json");
    let* response = await_js (Jv.apply (Jv.get Jv.global "fetch") [|
        Jv.of_jstr (Jstr.append (api ()) path);
        Jv.obj [| "method", Jv.of_string meth; "headers", headers; "cache", Jv.of_string "no-cache";
                  "body", (match body with Some b -> Jv.call Dom.json "stringify" [| b |] | None -> Jv.undefined) |] |]) in
    let status = Jv.to_int (Jv.get response "status") in
    if Js.truthy (Jv.get response "ok") then
      if raw then
        let* buffer = await_js (Jv.call response "arrayBuffer" [||]) in
        ok (Jv.new' (Jv.get Jv.global "Uint8Array") [| buffer |])
      else if status = 204 then ok Jv.null
      else await_js (Jv.call response "json" [||])
    else begin
      let* body_text = await_js (Jv.call response "text" [||]) in
      let message =
        try let m = Jv.get (Jv.call Dom.json "parse" [| body_text |]) "message" in if Jv.is_none m then body_text else m
        with Jv.Error _ -> body_text in
      (* A fine-grained token without the permission it needs *)
      let message =
        if status = 403 && Js.test not_accessible (text message) then
          Jv.of_string "the token lacks the permission Contents: Read and write on this repository \
                        (to add in the token's settings on GitHub: Permissions, Contents)"
        else message in
      fail status message
    end
  end

(* Checked (its user), then kept *)
let connect token =
  let* user = call ~token (v "/user") in
  let* () = save_account (Jv.obj [| "token", token; "login", Jv.get user "login" |]) in
  ok (Jv.get user "login")

let connected () = let* a = load_account () in ok (Js.truthy a)
let login () =
  let* a = load_account () in
  ok (if Js.truthy a then let l = Jv.get a "login" in if Jv.is_none l then Jv.null else l else Jv.null)
let disconnect () = save_account Jv.null

let repos_path name = Jstr.append (v "/repos/") (enc_path name)

(* The repositories the token reaches, last pushed first: [{ name, branch }] *)
let repos () =
  let* list = call (v "/user/repos?per_page=100&sort=pushed") in
  ok (Jv.of_list (fun r -> Jv.obj [| "name", Jv.get r "full_name"; "branch", Jv.get r "default_branch" |])
        (Jv.to_list Fun.id list))

(* { name, branch (the default), push (allowed) } *)
let repo_info name =
  let* r = call (repos_path name) in
  let permissions = Jv.get r "permissions" in
  let push = if Jv.is_none permissions then Jv.undefined else Jv.get permissions "push" in
  ok (Jv.obj [| "name", Jv.get r "full_name"; "branch", Jv.get r "default_branch";
                "push", Jv.of_bool (not (Jv.strict_equal push Jv.false')) |])

let branches name =
  let* list = call (Jstr.append (repos_path name) (v "/branches?per_page=100")) in
  ok (Jv.of_list (fun b -> Jv.get b "name") (Jv.to_list Fun.id list))

(* A new branch, at the commit sha *)
let create_branch name branch sha =
  let* _ = call ~meth:"POST" ~body:(Jv.obj [| "ref", Jv.of_jstr (Jstr.append (v "refs/heads/") branch); "sha", sha |])
      (Jstr.append (repos_path name) (v "/git/refs")) in
  ok ()

(* The commit at the head of a branch, or null (no such branch; an empty
   repository) *)
let head name branch =
  Fut.map (function
      | Ok r -> Ok (Jv.get (Jv.get r "object") "sha")
      | Error err ->
        let status = Jv.get (Jv.of_error err) "status" in
        if Jv.strict_equal status (Jv.of_int 404) || Jv.strict_equal status (Jv.of_int 409) then Ok Jv.null
        else Error err)
    (guard (fun () -> call (Jstr.concat [ repos_path name; v "/git/ref/heads/"; enc_path branch ])))

(* A repository of a project *)

type t = {
  project : Project.t;
  link : Jv.t;
  hooks : Sync.hooks;
  r : Jstr.t;
}

let str_field o k = Jv.to_jstr (Jv.get o k)
let dir t = let d = Jv.get t.link "dir" in if Js.truthy d then Some (text d) else None

let name t = Jstr.append (text (Jv.get t.link "repo")) (match dir t with Some d -> Jstr.append (v "/") d | None -> Jstr.empty)
let where t = Jstr.concat [ name t; v " ("; text (Jv.get t.link "branch"); v ")" ]

let save t = Project.set_state ("github:" ^ Jstr.to_string t.project.Project.id) t.link

let to_repo t path = match dir t with Some d -> Jstr.concat [ d; v "/"; path ] | None -> path

let make project link hooks = { project; link; hooks; r = repos_path (text (Jv.get link "repo")) }

type entry = { sha : Jv.t; mode : Jv.t }

(* The files of a commit under dir, synced: tree, and (path, { sha, mode })
   in the order of the tree *)
let list t commit =
  let* c = call (Jstr.concat [ t.r; v "/git/commits/"; text commit ]) in
  let* tree = call (Jstr.concat [ t.r; v "/git/trees/"; text (Jv.get (Jv.get c "tree") "sha"); v "?recursive=1" ]) in
  if Js.truthy (Jv.get tree "truncated") then fail 0 (Jv.of_string "the repository has too many files")
  else begin
    let prefix = match dir t with Some d -> Jstr.append d (v "/") | None -> Jstr.empty in
    let all = List.filter_map (fun e ->
        let path = str_field e "path" and size = Jv.get e "size" in
        if Jv.strict_equal (Jv.get e "type") (Jv.of_string "blob") && not (Jv.strict_equal (Jv.get e "mode") (Jv.of_string "120000"))
           && Jstr.starts_with ~prefix path && not (Jv.typeof size = v "number" && Jv.to_float size > max_size)
        then Some (Jstr.slice ~start:(Jstr.length prefix) path, { sha = Jv.get e "sha"; mode = Jv.get e "mode" })
        else None)
        (Jv.to_list Fun.id (Jv.get tree "tree")) in
    (* (a Map: a path given twice keeps its first place, its last value) *)
    let tbl = Js.Tbl.create 64 in
    List.iter (fun (p, e) -> Js.Tbl.replace tbl p e) all;
    let seen = Js.Tbl.create 64 in
    let unique = List.filter (fun (p, _) -> if Js.Tbl.mem seen p then false else (Js.Tbl.replace seen p (); true)) all in
    let synced = Sync.synced_paths (List.map fst unique) in
    ok (Jv.get tree "sha", List.map (fun p -> p, Js.Tbl.find tbl p) synced)
  end

let blob t sha =
  let* bytes = call ~raw:true (Jstr.concat [ t.r; v "/git/blobs/"; text sha ]) in
  ok (Tarray.of_jv bytes)

let repo_head t = head (text (Jv.get t.link "repo")) (text (Jv.get t.link "branch"))

let gone t = fail 404 (Jv.of_jstr (Jstr.concat [ v "the branch "; text (Jv.get t.link "branch"); v " is gone" ]))

let behind t =
  let* h = repo_head t in
  if not (Js.truthy h) && Js.truthy (Jv.get t.link "head") then gone t
  else ok (not (Jv.strict_equal h (Jv.get t.link "head")))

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

let base t = Jv.get t.link "base"
let known_keys base = Jv.to_list Jv.to_jstr (Jv.call (Jv.get Jv.global "Object") "keys" [| base |])

let changes t =
  let local = local t and base = base t in
  let rec go acc = function
    | [] -> ok (List.rev acc)
    | (path, data) :: rest ->
      let known = Jv.get' base path in
      if not (Js.truthy known) then go ({ path; kind = "added"; data = Some data } :: acc) rest
      else
        let* sha = blob_sha data in
        if not (Jv.strict_equal (Jv.of_jstr sha) (Jv.get known "sha")) then go ({ path; kind = "modified"; data = Some data } :: acc) rest
        else go acc rest in
  let* out = go [] local in
  let here = Js.Tbl.create 64 in
  List.iter (fun (p, _) -> Js.Tbl.replace here p ()) local;
  let deleted = List.filter_map (fun path ->
      if Js.Tbl.mem here path then None else Some { path; kind = "deleted"; data = None })
      (known_keys base) in
  ok (List.stable_sort (fun a b -> js_compare a.path b.path) (out @ deleted))

let same_bytes (a : Tarray.uint8 option) (b : Tarray.uint8 option) =
  match a, b with
  | None, None -> true
  | Some a, Some b ->
    a == b
    || (let n = Tarray.length a in
        n = Tarray.length b && (let rec go i = i = n || (Js.byte a i = Js.byte b i && go (i + 1)) in go 0))
  | _ -> false

let delete o k = ignore (Jv.call (Jv.get Jv.global "Reflect") "deleteProperty" [| o; Jv.of_jstr k |])

type pulled = { applied : int; removed : int; conflicts : int }

let pull t : pulled Fut.or_error =
  let* head = repo_head t in
  let link = t.link in
  if not (Js.truthy head) && Js.truthy (Jv.get link "head") then gone t
  else if Jv.strict_equal head (Jv.get link "head") then ok { applied = 0; removed = 0; conflicts = 0 }
  else begin
    let* tree, there = list t head in
    let base = base t and first = not (Js.truthy (Jv.get link "head")) and here = local t in
    let entry_of f =
      Jv.obj (Array.append [| "sha", f.sha |]
                (if not (Jv.strict_equal f.mode (Jv.of_string "100644")) then [| "mode", f.mode |] else [||])) in
    let table l = let t = Js.Tbl.create 64 in List.iter (fun (p, x) -> Js.Tbl.replace t p x) l; t in
    let there_tbl = table there and here_tbl = table here in
    let there_of = Js.Tbl.find_opt there_tbl and here_of = Js.Tbl.find_opt here_tbl in
    (* What to do: (path, file or None (removed), the project's bytes
       expected, a conflict copy?) *)
    let next = Js.merge base (Jv.obj [||]) in
    let conflicts = ref 0 in
    let paths =
      let seen = Js.Tbl.create 64 in
      List.filter (fun p -> if Js.Tbl.mem seen p then false else (Js.Tbl.replace seen p (); true))
        (List.map fst there @ known_keys base) in
    let rec each acc = function
      | [] -> ok (List.rev acc)
      | path :: rest ->
        let known = Jv.get' base path and file = there_of path and app = here_of path in
        let unchanged = match file with
          | Some f -> Js.truthy known && Jv.strict_equal (Jv.get known "sha") f.sha
          | None -> not (Js.truthy known) in
        if unchanged then each acc rest (* unchanged there *)
        else begin
          let* app_sha = match app with Some a -> let* s = blob_sha a in ok (Jv.of_jstr s) | None -> ok Jv.null in
          let file_sha = match file with Some f -> if Jv.is_none f.sha then Jv.null else f.sha | None -> Jv.null in
          if Jv.strict_equal app_sha file_sha then begin
            (* the same on both sides *)
            (match file with Some f -> Jv.set' next path (entry_of f) | None -> delete next path);
            each acc rest
          end else begin
            let app_changed = if Js.truthy known then not (Jv.strict_equal app_sha (Jv.get known "sha")) else app <> None in
            let acc = match file, app with
              | _ when not app_changed -> (path, file, app, false) :: acc (* changed there only *)
              | None, _ -> delete next path; acc (* deleted there, edited here: kept *)
              | Some _, None -> (path, file, None, false) :: acc (* deleted here, edited there: kept *)
              | Some f, Some _ when first && Jv.strict_equal (Jv.get link "prefer") (Jv.of_string "project") ->
                Jv.set' next path (entry_of f); acc (* kept: a change to commit *)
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
        if not (same_bytes current app) then begin
          let b = Jv.get' base path in
          if Js.truthy b then Jv.set' next path b else delete next path;
          if copy then decr conflicts
        end else match file with
          | Some f ->
            entries := (path, Option.get bytes) :: !entries;
            Jv.set' next path (entry_of f);
            if copy then entries := (Sync.conflict_name path, Option.get app) :: !entries
          | None ->
            if app <> None then removed := path :: !removed;
            delete next path)
      ops fetched;
    let entries = List.rev !entries and removed = List.rev !removed in
    if entries <> [] then t.hooks.apply entries;
    if removed <> [] then t.hooks.remove_paths removed;
    (* The files written before the base that says so (a reload in between:
       they would look changed here, and a commit undo the pull) *)
    let* () = Project.flush t.project in
    ignore (Jv.call (Jv.get Jv.global "Object") "assign" [| link; Jv.obj [| "head", head; "tree", tree; "base", next |] |]);
    let* () = save t in
    ok { applied = List.length entries; removed = List.length removed; conflicts = !conflicts }
  end

let pulled_js p = Jv.obj [| "applied", Jv.of_int p.applied; "removed", Jv.of_int p.removed; "conflicts", Jv.of_int p.conflicts |]

(* The project's changes as one commit on the branch (pulled first if it
   moved; a conflict then: no commit): sha (or null), files, pulled *)
let commit t message : (Jv.t * int * pulled option) Fut.or_error =
  let link = t.link in
  let rec attempt n pulled =
    let* head = repo_head t in
    if not (Js.truthy head) && Js.truthy (Jv.get link "head") then gone t
    else begin
      let* head, pulled, stop =
        if not (Jv.strict_equal head (Jv.get link "head")) then
          let* p = pull t in
          if p.conflicts <> 0 then ok (head, Some p, true) else ok (Jv.get link "head", Some p, false)
        else ok (head, pulled, false) in
      if stop then ok (Jv.null, 0, pulled)
      else
        let* changes = changes t in
        if changes = [] then ok (Jv.null, 0, pulled)
        else begin
          let base = Js.merge (base t) (Jv.obj [||]) in
          (* An empty repository: the API makes no commit there but through
             a file's contents; then all of them in one root commit instead *)
          let* head, tree, parents, force, rest =
            if Js.truthy head then ok (head, Jv.get link "tree", [ head ], false, changes)
            else begin
              let one = List.hd changes in
              let* put = call ~meth:"PUT"
                  ~body:(Jv.obj [| "message", message; "content", Jv.of_jstr (to_base64 (Option.get one.data));
                                   "branch", Jv.get link "branch" |])
                  (Jstr.concat [ t.r; v "/contents/"; enc_path (to_repo t one.path) ]) in
              Jv.set' base one.path (Jv.obj [| "sha", Jv.get (Jv.get put "content") "sha" |]);
              let c = Jv.get put "commit" in
              ok (Jv.get c "sha", Jv.get (Jv.get c "tree") "sha", [], true, List.tl changes)
            end in
          let* result =
            if rest = [] then ok (`Done head)
            else begin
              let rec entries acc = function
                | [] -> ok (List.rev acc)
                | c :: more ->
                  let known = Jv.get' base c.path in
                  let mode = let m = if Jv.is_none known then Jv.undefined else Jv.get known "mode" in
                    if Jv.is_none m then Jv.of_string "100644" else m in
                  if c.kind = "deleted" then begin
                    delete base c.path;
                    entries (Jv.obj [| "path", Jv.of_jstr (to_repo t c.path); "mode", mode; "type", Jv.of_string "blob";
                                       "sha", Jv.null |] :: acc) more
                  end else begin
                    let* b = call ~meth:"POST"
                        ~body:(Jv.obj [| "content", Jv.of_jstr (to_base64 (Option.get c.data)); "encoding", Jv.of_string "base64" |])
                        (Jstr.append t.r (v "/git/blobs")) in
                    let sha = Jv.get b "sha" in
                    Jv.set' base c.path
                      (Jv.obj (Array.append [| "sha", sha |]
                                 (if not (Jv.strict_equal mode (Jv.of_string "100644")) then [| "mode", mode |] else [||])));
                    entries (Jv.obj [| "path", Jv.of_jstr (to_repo t c.path); "mode", mode; "type", Jv.of_string "blob";
                                       "sha", sha |] :: acc) more
                  end in
              let* entries = entries [] rest in
              let* made = call ~meth:"POST" ~body:(Jv.obj [| "base_tree", tree; "tree", Jv.of_list Fun.id entries |])
                  (Jstr.append t.r (v "/git/trees")) in
              let tree = Jv.get made "sha" in
              let* c = call ~meth:"POST" ~body:(Jv.obj [| "message", message; "tree", tree; "parents", Jv.of_list Fun.id parents |])
                  (Jstr.append t.r (v "/git/commits")) in
              Fut.map (function
                  | Ok _ -> Ok (`Moved (Jv.get c "sha", tree))
                  | Error err ->
                    (* Moved meanwhile: pulled, and again *)
                    if Jv.strict_equal (Jv.get (Jv.of_error err) "status") (Jv.of_int 422) && not force && n < 2 then Ok `Again
                    else Error err)
                (guard (fun () ->
                     call ~meth:"PATCH" ~body:(Jv.obj [| "sha", Jv.get c "sha"; "force", Jv.of_bool force |])
                       (Jstr.concat [ t.r; v "/git/refs/heads/"; enc_path (text (Jv.get link "branch")) ])))
            end in
          let finish head tree =
            ignore (Jv.call (Jv.get Jv.global "Object") "assign" [| link; Jv.obj [| "head", head; "tree", tree; "base", base |] |]);
            let* () = save t in
            ok (head, List.length changes, pulled) in
          match result with
          | `Again -> attempt (n + 1) pulled
          | `Done head -> finish head tree
          | `Moved (head, tree) -> finish head tree
        end
    end in
  attempt 0 None

let exports =
  let promise ok f = Fut.to_promise ~ok (guard f) in
  let id x = x and undefined () = Jv.undefined in
  Jv.obj [|
    "githubAvailable", Jv.callback ~arity:1 (fun _ -> Jv.of_bool (available ()));
    "GitHubError", Jv.callback ~arity:2 error;
    "blobSha", Jv.callback ~arity:1 (fun bytes -> promise Jv.of_jstr (fun () -> blob_sha (Tarray.of_jv bytes)));
    "GitHub", Jv.obj [|
      "connected", Jv.callback ~arity:1 (fun _ -> promise Jv.of_bool connected);
      "login", Jv.callback ~arity:1 (fun _ -> promise id login);
      "connect", Jv.callback ~arity:1 (fun token -> promise id (fun () -> connect token));
      "disconnect", Jv.callback ~arity:1 (fun _ -> promise undefined disconnect);
      "repos", Jv.callback ~arity:1 (fun _ -> promise id repos);
      "repo", Jv.callback ~arity:1 (fun name -> promise id (fun () -> repo_info (text name)));
      "branches", Jv.callback ~arity:1 (fun name -> promise id (fun () -> branches (text name)));
      "createBranch", Jv.callback ~arity:3 (fun name branch sha ->
          promise undefined (fun () -> create_branch (text name) (text branch) sha));
      "head", Jv.callback ~arity:2 (fun name branch -> promise id (fun () -> head (text name) (text branch)));
    |];
    "GitHubRepo", Jv.callback ~arity:3 (fun project link hooks ->
        let t = make (Project.of_js project) link (Sync.hooks_of_js hooks) in
        let o = Jv.obj [|
            "_ml", Jv.repr t; "project", project; "link", link; "hooks", hooks;
            "save", Jv.callback ~arity:1 (fun _ -> promise undefined (fun () -> save t));
            "toRepo", Jv.callback ~arity:1 (fun path -> Jv.of_jstr (to_repo t (text path)));
            "list", Jv.callback ~arity:1 (fun commit ->
                promise (fun (tree, files) ->
                    let map = Jv.new' (Jv.get Jv.global "Map") [||] in
                    List.iter (fun (p, e) ->
                        ignore (Jv.call map "set" [| Jv.of_jstr p; Jv.obj [| "sha", e.sha; "mode", e.mode |] |])) files;
                    Jv.obj [| "tree", tree; "files", map |])
                  (fun () -> list t commit));
            "blob", Jv.callback ~arity:1 (fun sha -> promise Tarray.to_jv (fun () -> blob t sha));
            "head", Jv.callback ~arity:1 (fun _ -> promise id (fun () -> repo_head t));
            "behind", Jv.callback ~arity:1 (fun _ -> promise Jv.of_bool (fun () -> behind t));
            "local", Jv.callback ~arity:1 (fun _ ->
                let map = Jv.new' (Jv.get Jv.global "Map") [||] in
                List.iter (fun (p, d) -> ignore (Jv.call map "set" [| Jv.of_jstr p; Tarray.to_jv d |])) (local t);
                map);
            "changes", Jv.callback ~arity:1 (fun _ ->
                promise (Jv.of_list (fun c ->
                    Jv.obj (Array.append [| "path", Jv.of_jstr c.path; "kind", Jv.of_string c.kind |]
                              (match c.data with Some d -> [| "data", Tarray.to_jv d |] | None -> [||]))))
                  (fun () -> changes t));
            "pull", Jv.callback ~arity:1 (fun _ -> promise pulled_js (fun () -> pull t));
            "commit", Jv.callback ~arity:1 (fun message ->
                promise (fun (sha, files, pulled) ->
                    Jv.obj [| "sha", sha; "files", Jv.of_int files;
                              "pulled", (match pulled with Some p -> pulled_js p | None -> Jv.null) |])
                  (fun () -> commit t message));
          |] in
        Js.getter o "name" (fun () -> Jv.of_jstr (name t));
        Js.getter o "where" (fun () -> Jv.of_jstr (where t));
        Js.getter o "r" (fun () -> Jv.of_jstr t.r);
        o);
  |]
