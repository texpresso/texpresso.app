(* A GitHub repository the project is committed to and pulled from, on
   demand (github.ml); independent of the sync of app_folder.

   The repository is a Github.t, its link JSON (stored by Project).

   (A port of a section of the script of index.html.) *)

open Brr
open App

let ( let* ) = Sync.( let* )
let ok = Sync.ok

let github : Github.t option ref = ref None (* if linked *)
let behind = ref false
let busy = ref false
let timer = ref Jv.null
let local_timer = ref Jv.null
let poll_ms = 60000 (* how often the branch is checked (free when unchanged) *)
let title = "Commit the project to a GitHub repository, and pull from it"

let hooks = { App_folder.hooks with before = save_edits }

let where = Github.where
let message err = str (Jv.get (Jv.repr err) "message")
let status err = Jv.get (Jv.repr err) "status"
let error text = Jv.Error.v (v text)
let notify_error text = ignore (call "notify" [| Jv.of_jstr text; Jv.true' |])
let set_timeout f ms = Jv.call Jv.global "setTimeout" [| Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined); Jv.of_int ms |]
let clear_timeout t = ignore (Jv.call Jv.global "clearTimeout" [| t |])
let set_text id text = Dom.set_prop (el id) "textContent" (Jv.of_jstr text)

let show state text =
  let box = el "github-box" in
  Dom.set_prop box "hidden" (Jv.of_bool (!github = None));
  Jv.set (Dom.get_prop box "dataset") "state" (Jv.of_string state);
  set_text "github-status" text;
  Dom.set_prop (el "github-status") "title" (Jv.of_jstr text);
  let button = el "link-github" in
  El.set_at (v "aria-pressed") (Some (v (string_of_bool (!github <> None)))) button;
  Dom.set_prop button "title" (Jv.of_jstr (match !github with
      | Some repo -> Jstr.concat [ v "Linked to "; where repo; v ": press to unlink (the files stay on both sides)" ]
      | None -> v title));
  Dom.set_prop (el "github-commit") "disabled" (Jv.of_bool !busy);
  Dom.set_prop (el "github-pull") "disabled" (Jv.of_bool !busy)

(* The status: changes to commit, commits to pull (remote: the branch asked
   again) *)
let refresh ?(remote = false) () : unit Fut.t =
  match !github with
  | None -> Fut.return ()
  | Some _ when !busy -> Fut.return ()
  | Some repo ->
    let still () = match !github with Some r -> r == repo | None -> false in
    Fut.map (function
        | Ok n ->
          if still () && not !busy then begin
            show "idle" (Jstr.concat [
                where repo; v ": ";
                v (if n > 0 then Printf.sprintf "%d change%s to commit" n (if n > 1 then "s" else "") else "nothing to commit");
                (if !behind then v " · new commits to pull" else Jstr.empty) ]);
            El.set_class (v "due") !behind (el "github-pull");
            Dom.set_prop (el "github-commit") "disabled" (Jv.of_bool (n = 0))
          end
        | Error err -> if still () then show "error" (Jstr.concat [ where repo; v ": "; message err ]))
      (Sync.guard (fun () ->
           let* changes = Github.changes repo in
           let* () =
             if remote then
               let* b = Github.behind repo in
               behind := b; ok ()
             else ok () in
           ok (List.length changes)))

let rec poll () =
  clear_timeout !timer;
  if !github <> None then
    timer := set_timeout (fun () ->
        if Jv.strict_equal (Jv.get (Jv.get Jv.global "document") "visibilityState") (Jv.of_string "visible")
        then ignore (Fut.map poll (refresh ~remote:true ()))
        else poll ()) poll_ms

(* A dialog whose OK runs check (async: its value closes the dialog; an
   error is shown in it, the dialog stays): the value, or null if
   cancelled *)
let ask_dialog dialog (check : unit -> Jv.t Fut.or_error) init : Jv.t Fut.t =
  let form = Option.get (Dom.query dialog "form") and error = Dom.query dialog ".dlg-error" in
  let set_error text = Option.iter (fun e -> Dom.set_text e text) error in
  set_error Jstr.empty;
  let result = ref Jv.null and checking = ref false in
  let submit = Jv.callback ~arity:1 (fun e ->
      let submitter = Jv.get e "submitter" in
      if not (Jv.is_none submitter) && Jv.strict_equal (Jv.get submitter "value") (Jv.of_string "ok") then begin
        ignore (Jv.call e "preventDefault" [||]);
        if not !checking then begin
          checking := true;
          set_error Jstr.empty;
          ignore (Fut.map (fun r ->
              (match r with
               | Ok r -> result := r; ignore (Jv.call (El.to_jv dialog) "close" [| Jv.of_string "ok" |])
               | Error err -> set_error (message err));
              checking := false)
              (Sync.guard check))
        end
      end;
      Jv.undefined) in
  ignore (Jv.call (El.to_jv form) "addEventListener" [| Jv.of_string "submit"; submit |]);
  Dom.set_prop dialog "returnValue" (Jv.of_string "");
  init ();
  ignore (Jv.call (El.to_jv dialog) "showModal" [||]);
  let fut, set = Fut.create () in
  ignore (Jv.call (El.to_jv dialog) "addEventListener" [| Jv.of_string "close"; Jv.callback ~arity:1 (fun _ ->
      ignore (Jv.call (El.to_jv form) "removeEventListener" [| Jv.of_string "submit"; submit |]);
      set (if Jv.strict_equal (Dom.get_prop dialog "returnValue") (Jv.of_string "ok") then !result else Jv.null);
      Jv.undefined); Jv.obj [| "once", Jv.true' |] |]);
  fut

let value id = Jstr.trim (Jv.to_jstr (Dom.get_prop (el id) "value"))

(* A token asked for, checked and kept: connected? *)
let ask_token ?(why = "") () : bool Fut.or_error =
  let dialog = el "github-token-dialog" in
  let* r = Fut.map (fun r -> Ok r) (ask_dialog dialog (fun () ->
      let token = value "github-token" in
      Fut.map (function
          | Ok x -> Ok x
          | Error err -> Error (if Jv.strict_equal (status err) (Jv.of_int 401) then error "GitHub refused this token" else err))
        (Sync.guard (fun () -> Github.connect (Jv.of_jstr token))))
      (fun () ->
         Dom.set_prop (el "github-token") "value" (Jv.of_string "");
         Dom.set_text (Option.get (Dom.query dialog ".dlg-error")) (v why))) in
  ok (Js.truthy r)

let option value = let o = Dom.el "option" in Dom.set_prop o "value" value; o
let github_url = Js.re "^https:\\/\\/github\\.com\\/"
let git_suffix = Js.re ~flags:"g" "\\.git$|\\/+$"
let repo_name = Js.re "^[\\w.-]+\\/[\\w.-]+$"
let slashes = Js.re ~flags:"g" "^\\/+|\\/+$"

(* The repository, branch and folder to link to, chosen in a dialog:
   { repo, branch, dir, head }, or null *)
let choose_repo () : Jv.t Fut.or_error =
  let dialog = el "github-dialog" in
  let repo_in = el "github-repo" and branch_in = el "github-branch" and dir_in = el "github-dir" in
  let defaults = ref [] in
  ignore (Fut.map (function
      | Ok repos ->
        let repos = Jv.to_list Fun.id repos in
        defaults := List.rev_map (fun r -> Jv.to_jstr (Jv.get r "name"), Jv.get r "branch") repos;
        El.set_children (el "github-repos") (List.map (fun r -> option (Jv.get r "name")) repos)
      | Error _ -> ())
      (Sync.guard Github.repos));
  let branches () =
    let name = value "github-repo" in
    Dom.set_prop branch_in "placeholder"
      (match List.find_opt (fun (n, _) -> Jstr.equal n name) !defaults with
       | Some (_, b) -> b | None -> Jv.of_string "its default branch");
    if Js.index_of name (v "/") >= 0 then
      ignore (Fut.map (fun r ->
          let names = match r with Ok l -> Jv.to_list Fun.id l | Error _ -> [] in
          El.set_children (el "github-branches") (List.map option names))
          (Sync.guard (fun () -> Github.branches name)))
    else El.set_children (el "github-branches") [] in
  Dom.set_prop repo_in "onchange" (Jv.callback ~arity:1 (fun _ -> branches (); Jv.undefined));
  Dom.set_prop (el "github-disconnect") "onclick" (Jv.callback ~arity:1 (fun _ ->
      ignore (Jv.call (El.to_jv dialog) "close" [||]);
      ignore (Fut.map (function Ok _ -> notify (v "Disconnected from GitHub") | Error _ -> ())
                (Sync.guard Github.disconnect));
      Jv.undefined));
  ignore (Fut.map (function
      | Ok login -> set_text "github-account" (if Js.truthy login then Jstr.append (v "GitHub: ") (str login) else v "GitHub")
      | Error _ -> ())
      (Sync.guard Github.login));
  Fut.map (fun r -> Ok r) (ask_dialog dialog (fun () ->
      let name = Js.replace git_suffix ~by:"" (Js.replace github_url ~by:"" (value "github-repo")) in
      if not (Js.test repo_name name) then Fut.return (Error (error "The repository: owner/name"))
      else
        let* repo = Fut.map (function
            | Ok r -> Ok r
            | Error err -> Error (if Jv.strict_equal (status err) (Jv.of_int 404)
                                  then Jv.Error.v (Jstr.concat [ v "No repository "; name;
                                                                 v " that the token reaches (its Repository access, on GitHub)" ])
                                  else err))
            (Sync.guard (fun () -> Github.repo_info name)) in
        let branch = let b = value "github-branch" in if Jstr.is_empty b then Jv.get repo "branch" else Jv.of_jstr b in
        let dir = Js.replace slashes ~by:"" (value "github-dir") in
        let rname = Jv.get repo "name" in
        let* head = Github.head (Github.text rname) (Github.text branch) in
        (* No such branch: made from the default one (none there: the
           repository is empty, the first commit makes it) *)
        let* from = if Js.truthy head then ok Jv.false' else Github.head (Github.text rname) (Github.text (Jv.get repo "branch")) in
        let* head =
          if Js.truthy from then
            if not (Jv.to_bool (Jv.call Jv.global "confirm" [| Jv.of_jstr (Jstr.concat [
                v "Make the branch "; str branch; v " in "; str rname; v ", from "; str (Jv.get repo "branch"); v "?" ]) |]))
            then Fut.return (Error (error ""))
            else
              let* () = Github.create_branch (Github.text rname) (Github.text branch) from in
              ok from
          else ok head in
        if not (Js.truthy (Jv.get repo "push")) then
          notify_error (Jstr.concat [ v "The token may not push to "; str rname; v ": pulling only" ]);
        ok (Jv.obj [| "repo", rname; "branch", branch; "dir", Jv.of_jstr dir; "head", head |]))
      (fun () ->
         List.iter (fun e -> Dom.set_prop e "value" (Jv.of_string "")) [ repo_in; branch_in; dir_in ];
         branches ()))

(* What runs on GitHub, one at a time: a refused token asks for another,
   and runs again *)
let run what (f : unit -> unit Fut.or_error) : unit Fut.t =
  if !busy then Fut.return ()
  else begin
    busy := true;
    show "busy" (Jstr.append (v what) (v "…"));
    let rec attempt n =
      Fut.bind (Sync.guard f) (function
          | Ok () -> ok ()
          | Error err when Jv.strict_equal (status err) (Jv.of_int 401) && n = 0 ->
            let* again = ask_token ~why:"GitHub refused the token: another one?" () in
            if again then attempt 1 else Fut.return (Error err)
          | Error err -> Fut.return (Error err)) in
    Fut.bind (attempt 0) (fun r ->
        (match r with
         | Ok () -> ()
         | Error err ->
           Console.warn [ Jv.of_string "github:"; Jv.repr err ];
           notify_error (message err));
        busy := false;
        refresh ~remote:true ())
  end

let pulled_text where { Github.applied; removed; conflicts } =
  if conflicts <> 0 then
    Jstr.concat [ v "Pulled from "; where; v (Printf.sprintf ": %d file(s) changed on both sides: the repository's version is kept, " conflicts);
                  v "the project's saved as NAME.conflict.EXT. Merge them, then commit." ]
  else if applied <> 0 || removed <> 0 then
    Jstr.concat [ v "Pulled from "; where; v (Printf.sprintf ": %d file(s) updated" applied);
                  (if removed <> 0 then v (Printf.sprintf ", %d removed" removed) else Jstr.empty) ]
  else Jstr.append where (v ": up to date")

let pull () =
  let repo = Option.get !github in
  run "Pulling" (fun () ->
      let* pulled = Github.pull repo in
      behind := false;
      ignore (call "notify" [| Jv.of_jstr (pulled_text (where repo) pulled); Jv.false' |]);
      ok ())

let commit () =
  let repo = Option.get !github in
  Fut.bind (Sync.guard (fun () -> Github.changes repo)) (function
      | Error err -> notify_error (message err); Fut.return ()
      | Ok changes ->
        if changes = [] then (notify (v "Nothing to commit"); Fut.return ())
        else
          let dialog = el "github-commit-dialog" in
          Fut.bind (ask_dialog dialog (fun () ->
              let text = value "github-message" in
              if Jstr.is_empty text then Fut.return (Error (error "")) else ok (Jv.of_jstr text))
              (fun () ->
                 Dom.set_text (Option.get (Dom.query dialog ".dlg-title")) (Jstr.append (v "Commit to ") (where repo));
                 El.set_children (el "github-changes") (List.map (fun (c : Github.change) ->
                     let li = Dom.el "li" in
                     Dom.set_prop li "className" (Jv.of_string c.kind);
                     Dom.set_prop li "textContent" (Jv.of_jstr c.path);
                     Dom.set_prop li "title" (Jv.of_jstr (Jstr.concat [ c.path; v ": "; v c.kind ]));
                     li) changes);
                 Dom.set_prop (el "github-message") "value" (Jv.of_string "")))
            (fun message ->
               if not (Js.truthy message) then Fut.return ()
               else run "Committing" (fun () ->
                   let* sha, files, pulled = Github.commit repo message in
                   (match pulled with
                    | Some p when p.conflicts <> 0 ->
                      notify_error (Jstr.append (pulled_text (where repo) p) (v " Nothing committed yet."))
                    | _ when not (Js.truthy sha) ->
                      notify (match pulled with
                          | Some p -> Jstr.append (pulled_text (where repo) p) (v ": nothing left to commit")
                          | None -> v "Nothing to commit")
                    | _ ->
                      notify (Jstr.concat [ v "Committed "; v (string_of_int files); v " file(s) to "; where repo;
                                            (if pulled <> None then v ", after pulling its changes" else Jstr.empty) ]));
                   ok ())))

let start link =
  let repo = Github.make (project_ml ()) link hooks in
  github := Some repo;
  behind := false;
  show "idle" (where repo);
  poll ()

let state_key () = "github:" ^ Jstr.to_string (project_ml ()).id

let unlink () : unit Fut.or_error =
  let w = where (Option.get !github) in
  clear_timeout !timer;
  let* () = Project.set_state (state_key ()) Jv.null in
  github := None;
  show "idle" Jstr.empty;
  notify (Jstr.concat [ v "No longer linked to "; w; v ": the files stay in the repository and in the project." ]);
  ok ()

let size () = Jv.to_int (Jv.get (files ()) "size")

let link_clicked () : unit Fut.or_error =
  match !github with
  | Some repo ->
    if Jv.to_bool (Jv.call Jv.global "confirm" [| Jv.of_jstr (Jstr.concat [
        v "Unlink "; where repo; v "? (the files stay in the repository and in the project)" ]) |])
    then unlink () else ok ()
  | None ->
    let connected = Sync.guard (fun () ->
        let* c = Github.connected () in
        if c then ok true else ask_token ()) in
    Fut.bind connected (function
        | Error err -> notify_error (Jstr.append (v "Not connected to GitHub: ") (message err)); ok ()
        | Ok false -> ok ()
        | Ok true ->
          Fut.bind (Sync.guard choose_repo) (function
              | Error err -> notify_error (message err); ok ()
              | Ok chosen when not (Js.truthy chosen) -> ok ()
              | Ok chosen ->
                save_edits ();
                let g k = Jv.get chosen k in
                let link = Jv.obj [| "repo", g "repo"; "branch", g "branch"; "dir", g "dir"; "head", Jv.null;
                                     "tree", Jv.null; "base", Jv.obj [||]; "prefer", Jv.of_string "folder" |] in
                (* The first time: what the repository's files replace or join *)
                let there = Sync.guard (fun () ->
                    if Js.truthy (g "head") then
                      let* _, files = Github.list (Github.make (project_ml ()) link hooks) (g "head") in
                      ok (List.map fst files)
                    else ok []) in
                Fut.bind there (function
                    | Error err -> notify_error (message err); ok ()
                    | Ok there ->
                      let* go =
                        if there <> [] && size () > 0 then
                          let has_document = List.exists (fun p -> Jstr.equal (Project.extension p) (v "tex")) there in
                          let name = Jstr.concat [ str (g "repo"); (if Js.truthy (g "dir") then Jstr.append (v "/") (str (g "dir")) else Jstr.empty);
                                                   v " ("; str (g "branch"); v ")" ] in
                          let* prefer = Fut.map (fun p -> Ok p) (App_folder.ask_folder ~kind:"github" name (List.length there) (size ()) has_document) in
                          if not (Js.truthy prefer) then ok false
                          else if Jv.strict_equal prefer (Jv.of_string "replace") then
                            let* () = Project.clear (project_ml ()) in ok true
                          else (Jv.set link "prefer" prefer; ok true)
                        else ok true in
                      if not go then ok ()
                      else
                        let* () = Project.set_state (state_key ()) link in
                        start link;
                        if Js.truthy (g "head") then Fut.map (fun () -> Ok ()) (pull ())
                        else Fut.map (fun () -> Ok ()) (refresh ()))))

let setup () =
  ignore (Jv.call (project ()) "onChange" [| Jv.callback ~arity:1 (fun _ ->
      clear_timeout !local_timer;
      if !github <> None then local_timer := set_timeout (fun () -> ignore (refresh ())) 1000;
      Jv.undefined) |]);
  ignore (Jv.call Jv.global "addEventListener" [| Jv.of_string "focus"; Jv.callback ~arity:1 (fun _ ->
      if !github <> None then ignore (refresh ~remote:true ()); Jv.undefined) |]);
  Dom.on' (el "link-github") Ev.click (fun _ -> ignore (link_clicked ()));
  Dom.on' (el "github-pull") Ev.click (fun _ -> if !github <> None then ignore (pull ()));
  Dom.on' (el "github-commit") Ev.click (fun _ -> if !github <> None then ignore (commit ()))
