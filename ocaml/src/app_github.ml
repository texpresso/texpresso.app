(* (A port of a section of the script of index.html.) *)

open Brr
open App

module J = Json_value

let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok

let github : Github.t option ref = ref None (* if linked *)
let behind = ref false
let busy = ref false
let timer = ref None
let local_timer = ref None
let poll_ms = 60000 (* how often the branch is checked (free when unchanged) *)
let title = "Commit the project to a GitHub repository, and pull from it"

let hooks = { App_folder.hooks with before = save_edits }

let where = Github.where
let message = Js_error.message
let refused err code = match Js_error.status err with Some s -> s = code | None -> false
let error text = Js_error.v (v text)
let notify_error text = notify ~is_error:true text
let set_timeout f ms = Some (G.set_timeout ~ms f)
let clear_timeout t = Option.iter G.stop_timer t
let set_text id text = Dom.set_text (el id) text
let disabled = El.Prop.bool (v "disabled")

let show state text =
  let box = el "github-box" in
  El.set_prop El.Prop.hidden (Option.is_none !github) box;
  El.set_at (v "data-state") (Some (v state)) box;
  set_text "github-status" text;
  El.set_prop El.Prop.title text (el "github-status");
  let button = el "link-github" in
  El.set_at (v "aria-pressed") (Some (v (string_of_bool (Option.is_some !github)))) button;
  El.set_prop El.Prop.title (match !github with
      | Some repo -> Jstr.concat [ v "Linked to "; where repo; v ": press to unlink (the files stay on both sides)" ]
      | None -> v title) button;
  El.set_prop disabled !busy (el "github-commit");
  El.set_prop disabled !busy (el "github-pull")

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
            El.set_prop disabled (n = 0) (el "github-commit")
          end
        | Error err -> if still () then show "error" (Jstr.concat [ where repo; v ": "; message err ]))
      (Fut_result.guard (fun () ->
           let* changes = Github.changes repo in
           let* () =
             if remote then
               let* b = Github.behind repo in
               behind := b; ok ()
             else ok () in
           ok (List.length changes)))

let rec poll () =
  clear_timeout !timer;
  if Option.is_some !github then
    timer := set_timeout (fun () ->
        if Jstr.equal (Document.visibility_state G.document) Document.Visibility_state.visible
        then ignore (Fut.map poll (refresh ~remote:true ()))
        else poll ()) poll_ms

(* A dialog whose OK runs check (async: its value closes the dialog; an
   error is shown in it, the dialog stays): the value, or None if
   cancelled *)
let ask_dialog dialog (check : unit -> 'a Fut.or_error) init : 'a option Fut.t =
  let form = Option.get (Dom.query dialog "form") and error = Dom.query dialog ".dlg-error" in
  let set_error text = Option.iter (fun e -> Dom.set_text e text) error in
  set_error Jstr.empty;
  let result = ref None and checking = ref false in
  let submit = Dom.on form Dom.submit (fun e ->
      match Dom_more.submitter e with
      | Some s when Jstr.equal (El.prop El.Prop.value s) (v "ok") ->
        Ev.prevent_default e;
        if not !checking then begin
          checking := true;
          set_error Jstr.empty;
          ignore (Fut.map (fun r ->
              (match r with
               | Ok r -> result := Some r; Dom_more.close_with dialog (v "ok")
               | Error err -> set_error (message err));
              checking := false)
              (Fut_result.guard check))
        end
      | _ -> ()) in
  Dom_more.set_return_value dialog Jstr.empty;
  init ();
  Dom_more.show_modal dialog;
  let fut, set = Fut.create () in
  Dom.on' ~opts:(Ev.listen_opts ~once:true ()) dialog Ev.close (fun _ ->
      Ev.unlisten submit;
      set (if Jstr.equal (Dom_more.return_value dialog) (v "ok") then !result else None));
  fut

let value id = Jstr.trim (El.prop El.Prop.value (el id))

(* A token asked for, checked and kept: connected? *)
let ask_token ?(why = "") () : bool Fut.or_error =
  let dialog = el "github-token-dialog" in
  let* r = Fut.map (fun r -> Ok r) (ask_dialog dialog (fun () ->
      let token = value "github-token" in
      Fut.map (function
          | Ok x -> Ok x
          | Error err -> Error (if refused err 401 then error "GitHub refused this token" else err))
        (Fut_result.guard (fun () -> Github.connect token)))
      (fun () ->
         El.set_prop El.Prop.value Jstr.empty (el "github-token");
         Dom.set_text (Option.get (Dom.query dialog ".dlg-error")) (v why))) in
  (* (the login: connected when not empty) *)
  ok (match r with Some login -> not (Jstr.is_empty login) | None -> false)

let option value = let o = Dom.el "option" in El.set_prop El.Prop.value value o; o
let github_url = Js.re "^https:\\/\\/github\\.com\\/"
let git_suffix = Js.re ~flags:"g" "\\.git$|\\/+$"
let repo_name = Js.re "^[\\w.-]+\\/[\\w.-]+$"
let slashes = Js.re ~flags:"g" "^\\/+|\\/+$"

(* The repository, branch and folder chosen, and the head of the branch *)
type chosen = { repo : Jstr.t; branch : Jstr.t; dir : Jstr.t; head : Jstr.t option }

(* The repository, branch and folder to link to, chosen in a dialog, or
   None *)
let choose_repo () : chosen option Fut.or_error =
  let dialog = el "github-dialog" in
  let repo_in = el "github-repo" and branch_in = el "github-branch" and dir_in = el "github-dir" in
  let defaults = ref [] in
  ignore (Fut.map (function
      | Ok repos ->
        defaults := List.rev_map (fun (r : Github.repo) -> r.name, r.branch) repos;
        El.set_children (el "github-repos") (List.map (fun (r : Github.repo) -> option r.name) repos)
      | Error _ -> ())
      (Fut_result.guard Github.repos));
  let branches () =
    let name = value "github-repo" in
    El.set_prop (El.Prop.jstr (v "placeholder"))
      (match List.find_opt (fun (n, _) -> Js.Str.equal n name) !defaults with
       | Some (_, b) -> b | None -> v "its default branch") branch_in;
    if Js.index_of name (v "/") >= 0 then
      ignore (Fut.map (fun r ->
          let names = match r with Ok l -> l | Error _ -> [] in
          El.set_children (el "github-branches") (List.map option names))
          (Fut_result.guard (fun () -> Github.branches name)))
    else El.set_children (el "github-branches") [] in
  Dom_more.set_handler repo_in "change" branches;
  Dom_more.set_handler (el "github-disconnect") "click" (fun () ->
      Dom_more.close dialog;
      ignore (Fut.map (function Ok _ -> notify (v "Disconnected from GitHub") | Error _ -> ())
                (Fut_result.guard Github.disconnect)));
  ignore (Fut.map (function
      | Ok login ->
        set_text "github-account" (match login with
            | Some login when not (Jstr.is_empty login) -> Jstr.append (v "GitHub: ") login
            | _ -> v "GitHub")
      | Error _ -> ())
      (Fut_result.guard Github.login));
  Fut.map (fun r -> Ok r) (ask_dialog dialog (fun () ->
      let name = Js.replace git_suffix ~by:"" (Js.replace github_url ~by:"" (value "github-repo")) in
      if not (Js.test repo_name name) then Fut.return (Error (error "The repository: owner/name"))
      else
        let* repo = Fut.map (function
            | Ok r -> Ok r
            | Error err -> Error (if refused err 404
                                  then Js_error.v (Jstr.concat [ v "No repository "; name;
                                                                 v " that the token reaches (its Repository access, on GitHub)" ])
                                  else err))
            (Fut_result.guard (fun () -> Github.repo_info name)) in
        let branch = let b = value "github-branch" in if Jstr.is_empty b then repo.default_branch else b in
        let dir = Js.replace slashes ~by:"" (value "github-dir") in
        let rname = repo.full_name in
        let* head = Github.head rname branch in
        (* No such branch: made from the default one (none there: the
           repository is empty, the first commit makes it) *)
        let* from = if Option.is_some head then ok None else Github.head rname repo.default_branch in
        let* head =
          match from with
          | Some from ->
            if not (Dom_more.confirm (Jstr.concat [
                v "Make the branch "; branch; v " in "; rname; v ", from "; repo.default_branch; v "?" ]))
            then Fut.return (Error (error ""))
            else
              let* () = Github.create_branch rname branch from in
              ok (Some from)
          | None -> ok head in
        if not repo.push then
          notify_error (Jstr.concat [ v "The token may not push to "; rname; v ": pulling only" ]);
        ok { repo = rname; branch; dir; head })
      (fun () ->
         List.iter (fun e -> El.set_prop El.Prop.value Jstr.empty e) [ repo_in; branch_in; dir_in ];
         branches ()))

(* What runs on GitHub, one at a time: a refused token asks for another,
   and runs again *)
let run what (f : unit -> unit Fut.or_error) : unit Fut.t =
  if !busy then Fut.return ()
  else begin
    busy := true;
    show "busy" (Jstr.append (v what) (v "…"));
    let rec attempt n =
      Fut.bind (Fut_result.guard f) (function
          | Ok () -> ok ()
          | Error err when refused err 401 && n = 0 ->
            let* again = ask_token ~why:"GitHub refused the token: another one?" () in
            if again then attempt 1 else Fut.return (Error err)
          | Error err -> Fut.return (Error err)) in
    Fut.bind (attempt 0) (fun r ->
        (match r with
         | Ok () -> ()
         | Error err ->
           Console.warn [ v "github:"; err ];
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
      notify ((pulled_text (where repo) pulled));
      ok ())

let commit () =
  let repo = Option.get !github in
  Fut.bind (Fut_result.guard (fun () -> Github.changes repo)) (function
      | Error err -> notify_error (message err); Fut.return ()
      | Ok changes ->
        if List.is_empty changes then (notify (v "Nothing to commit"); Fut.return ())
        else
          let dialog = el "github-commit-dialog" in
          Fut.bind (ask_dialog dialog (fun () ->
              let text = value "github-message" in
              if Jstr.is_empty text then Fut.return (Error (error "")) else ok text)
              (fun () ->
                 Dom.set_text (Option.get (Dom.query dialog ".dlg-title")) (Jstr.append (v "Commit to ") (where repo));
                 El.set_children (el "github-changes") (List.map (fun (c : Github.change) ->
                     let li = Dom.el ~cls:c.kind ~text:c.path "li" in
                     El.set_prop El.Prop.title (Jstr.concat [ c.path; v ": "; v c.kind ]) li;
                     li) changes);
                 El.set_prop El.Prop.value Jstr.empty (el "github-message")))
            (function
              | None -> Fut.return ()
              | Some message -> run "Committing" (fun () ->
                   let* sha, files, pulled = Github.commit repo message in
                   (match pulled with
                    | Some p when p.conflicts <> 0 ->
                      notify_error (Jstr.append (pulled_text (where repo) p) (v " Nothing committed yet."))
                    | _ when Option.is_none sha ->
                      notify (match pulled with
                          | Some p -> Jstr.append (pulled_text (where repo) p) (v ": nothing left to commit")
                          | None -> v "Nothing to commit")
                    | _ ->
                      notify (Jstr.concat [ v "Committed "; v (string_of_int files); v " file(s) to "; where repo;
                                            (if Option.is_some pulled then v ", after pulling its changes" else Jstr.empty) ]));
                   ok ())))

let start link =
  let repo = Github.make (project ()) link hooks in
  github := Some repo;
  behind := false;
  show "idle" (where repo);
  poll ()

let state_key () = "github:" ^ Jstr.to_string (project ()).id

let unlink () : unit Fut.or_error =
  let w = where (Option.get !github) in
  clear_timeout !timer;
  let* () = Project.set_state (state_key ()) None in
  github := None;
  show "idle" Jstr.empty;
  notify (Jstr.concat [ v "No longer linked to "; w; v ": the files stay in the repository and in the project." ]);
  ok ()

let size () = Project.size (project ())

let link_clicked () : unit Fut.or_error =
  match !github with
  | Some repo ->
    if Dom_more.confirm (Jstr.concat [
        v "Unlink "; where repo; v "? (the files stay in the repository and in the project)" ])
    then unlink () else ok ()
  | None ->
    let connected = Fut_result.guard (fun () ->
        let* c = Github.connected () in
        if c then ok true else ask_token ()) in
    Fut.bind connected (function
        | Error err -> notify_error (Jstr.append (v "Not connected to GitHub: ") (message err)); ok ()
        | Ok false -> ok ()
        | Ok true ->
          Fut.bind (Fut_result.guard choose_repo) (function
              | Error err -> notify_error (message err); ok ()
              | Ok None -> ok ()
              | Ok (Some chosen) ->
                save_edits ();
                let link = J.obj [ "repo", J.of_jstr chosen.repo; "branch", J.of_jstr chosen.branch; "dir", J.of_jstr chosen.dir;
                                   "head", J.null; "tree", J.null; "base", J.obj []; "prefer", J.of_string "folder" ] in
                (* The first time: what the repository's files replace or join *)
                let there = Fut_result.guard (fun () ->
                    match chosen.head with
                    | Some head ->
                      let* _, files = Github.list (Github.make (project ()) (J.to_json link) hooks) head in
                      ok (List.map fst files)
                    | None -> ok []) in
                Fut.bind there (function
                    | Error err -> notify_error (message err); ok ()
                    | Ok there ->
                      let* go =
                        if not (List.is_empty there) && size () > 0 then
                          let has_document = List.exists (fun p -> Js.Str.equal (Project.extension p) (v "tex")) there in
                          let name = Jstr.concat [ chosen.repo; (if Jstr.is_empty chosen.dir then Jstr.empty else Jstr.append (v "/") chosen.dir);
                                                   v " ("; chosen.branch; v ")" ] in
                          let* prefer = Fut.map (fun p -> Ok p)
                              (App_folder.ask_folder ~kind:"github" name (List.length there) (size ()) has_document) in
                          (match prefer with
                           | None -> ok false
                           | Some "replace" -> let* () = Project.clear (project ()) in ok true
                           | Some prefer -> J.set link "prefer" (J.of_string prefer); ok true)
                        else ok true in
                      if not go then ok ()
                      else
                        let* () = Project.set_state (state_key ()) (Some (Idb.Value.of_json link)) in
                        start (J.to_json link);
                        if Option.is_some chosen.head then Fut.map (fun () -> Ok ()) (pull ())
                        else Fut.map (fun () -> Ok ()) (refresh ()))))

let setup () =
  Project.on_change (project ()) (fun _ ->
      clear_timeout !local_timer;
      if Option.is_some !github then local_timer := set_timeout (fun () -> ignore (refresh ())) 1000);
  ignore (Ev.listen Ev.focus (fun _ -> if Option.is_some !github then ignore (refresh ~remote:true ()))
            (Window.as_target G.window));
  Dom.on' (el "link-github") Ev.click (fun _ -> ignore (link_clicked ()));
  Dom.on' (el "github-pull") Ev.click (fun _ -> if Option.is_some !github then ignore (pull ()));
  Dom.on' (el "github-commit") Ev.click (fun _ -> if Option.is_some !github then ignore (commit ()))
