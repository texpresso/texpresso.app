(* Projects: switching opens the page again on the other one. The
   projects, the last edited first: open one, rename, duplicate or delete
   it (changing project is rare: a dialog, not the header). Another bundle
   or engine for the project opens the page again too.

   The records of the projects (Project.list) are JSON (Jv).

   (A port of a section of the script of index.html.) *)

open Brr
open App

let ( let* ) = Sync.( let* )
let ok = Sync.ok

let ago = lazy (Jv.new' (Jv.get (Jv.get Jv.global "Intl") "RelativeTimeFormat")
                  [| Jv.undefined; Jv.obj [| "numeric", Jv.of_string "auto" |] |])
let now () = Jv.to_float (Jv.call (Jv.get Jv.global "Date") "now" [||])
let math_round x = Jv.call (Jv.get Jv.global "Math") "round" [| Jv.of_float x |]

let edited_ago time =
  let s = (time -. now ()) /. 1000. in
  let units = [ "year", 31536000.; "month", 2592000.; "week", 604800.; "day", 86400.; "hour", 3600.; "minute", 60. ] in
  match List.find_opt (fun (_, n) -> Float.abs s >= n) units with
  | Some (unit, n) -> Jv.to_jstr (Jv.call (Lazy.force ago) "format" [| math_round (s /. n); Jv.of_string unit |])
  | None -> v "just now"

let prompt message default =
  let r = Jv.call Jv.global "prompt" [| Jv.of_string message; Jv.of_jstr default |] in
  if Jv.is_none r then None else Some (Jstr.trim (Jv.to_jstr r))
let confirm message = Jv.to_bool (Jv.call Jv.global "confirm" [| Jv.of_jstr message |])

let id_of p = str (Jv.get p "id")
let name_of p = str (Jv.get p "name")
let is_current p = Jv.strict_equal (Jv.get p "id") (Jv.of_jstr (project_ml ()).id)

let open_project id =
  let params = hash_params () in
  ignore (Jv.call params "set" [| Jv.of_string "project"; Jv.of_jstr id |]);
  Jv.set (Jv.get Jv.global "location") "hash" (Jv.of_jstr (Jstr.append (v "#") (str params))) (* see hashchange *)

let rec render_projects () =
  let p = project_ml () in
  Dom.set_text (el "project-name") p.name;
  Jv.set (Jv.get Jv.global "document") "title" (Jv.of_jstr (Jstr.append p.name (v " — TeXpresso")));
  if Js.truthy (Dom.get_prop (el "projects-dialog") "open") then ignore (render_list ())

and render_list () : unit Fut.or_error =
  let* list = Project.list () in
  let t = project_ml () in
  let current p = if Jv.strict_equal (Jv.get p "id") (Jv.of_jstr t.id) then 1. else 0. in
  let cmp a b =
    let d = current b -. current a in
    let d = if d <> 0. then d else Jv.to_float (Jv.get b "modified") -. Jv.to_float (Jv.get a "modified") in
    if Float.is_nan d || d = 0. then 0 else if d < 0. then -1 else 1 in
  let list = List.stable_sort cmp (Jv.to_list Fun.id list) in
  let list =
    if List.exists is_current list then list
    else Jv.obj [| "id", Jv.of_jstr t.id; "name", Jv.of_jstr t.name; "engine", t.engine; "modified", Jv.of_float (now ()) |]
         :: list in
  El.set_children (el "projects-list") (List.map (fun p ->
      let li = Dom.el "li" and current = is_current p in
      El.set_class (v "current") current li;
      let open_ = Dom.el "button" in
      Dom.set_prop open_ "type" (Jv.of_string "button");
      Dom.set_prop open_ "className" (Jv.of_string "open");
      Dom.set_prop open_ "textContent" (Jv.get p "name");
      Dom.set_prop open_ "title" (Jv.of_jstr (if current then v "The project open" else Jstr.append (v "Open ") (name_of p)));
      let info = Dom.el "small" in
      let engine =
        let e = Jv.call (Config.get "ENGINES") "get" [| Jv.get p "engine" |] in
        if Jv.is_none e then Jv.call (Config.get "ENGINES") "get" [| Jv.of_string "xetex" |] else e in
      let parts = [ (if current then Jv.of_string "open" else Jv.null); engine;
                    Jv.of_jstr (Jstr.append (v "edited ") (edited_ago (Jv.to_float (Jv.get p "modified"))));
                    (if Js.truthy (Jv.get p "share") then Jv.of_string "shared" else Jv.null) ] in
      Dom.set_text info (Jstr.concat ~sep:(v " · ") (List.map str (List.filter Js.truthy parts)));
      El.append_children open_ [ info ];
      if not current then Dom.on' open_ Ev.click (fun _ -> open_project (id_of p));
      let actions = Dom.el "span" in
      Dom.set_prop actions "className" (Jv.of_string "actions");
      List.iter (fun (label, run) ->
          let b = Dom.el "button" in
          Dom.set_prop b "type" (Jv.of_string "button");
          Dom.set_text b (v label);
          Dom.set_prop b "title" (Jv.of_jstr (Jstr.concat [ v label; v " "; name_of p ]));
          Dom.on' b Ev.click (fun _ -> run p);
          El.append_children actions [ b ])
        [ "Rename", (fun p -> ignore (rename p)); "Duplicate", (fun p -> ignore (duplicate p));
          "Delete", (fun p -> ignore (delete p)) ];
      El.append_children li [ open_; actions ];
      li) list);
  ok ()

and rename p : unit Fut.or_error =
  match prompt "New name of the project:" (name_of p) with
  | Some name when not (Jstr.is_empty name) && not (Jstr.equal name (name_of p)) ->
    let* () =
      if is_current p then begin
        let* () = Project.set_name (project_ml ()) name in
        let shared = shared () in
        if not (Jv.is_none shared) then ignore (Jv.call shared "setName" [| Jv.of_jstr name |]);
        ok ()
      end else Project.set_name_of (id_of p) (Jv.of_jstr name) in
    render_projects ();
    render_list ()
  | _ -> ok ()

and duplicate p : unit Fut.or_error =
  match prompt "Name of the copy:" (Jstr.append (name_of p) (v " (copy)")) with
  | Some name when not (Jstr.is_empty name) ->
    let* () = if is_current p then (save_edits (); Project.flush (project_ml ())) else ok () in
    let* id = Project.copy (id_of p) (Jv.of_jstr name) in
    if Js.truthy id then open_project (str id);
    ok ()
  | _ -> ok ()

and delete p : unit Fut.or_error =
  if not (confirm (Jstr.concat [ v "Delete the project \""; name_of p; v "\" and all its files? This cannot be undone." ]))
  then ok ()
  else begin
    (try ignore (Jv.call (Dom.storage ()) "removeItem" [| Jv.of_jstr (ai_conversation_key (id_of p)) |])
     with Jv.Error _ -> ());
    let forget share = if Js.truthy share then Fut.map (fun () -> Ok ()) (Collab.forget_share share) else ok () in
    if not (is_current p) then begin
      let* () = forget (Jv.get p "share") in
      let* () = Project.delete_project (id_of p) in
      render_list ()
    end else begin
      let t = project_ml () in
      Project.discard t;
      let shared = shared () in
      let* _ = if Jv.is_none shared then ok Jv.undefined else Sync.await_js (Jv.call shared "clear" [||]) in
      set_shared Jv.null;
      let* () = forget t.share in
      let* () = Project.delete_project t.id in
      let* others = Project.list () in
      let others = List.stable_sort (fun a b ->
          let d = Jv.to_float (Jv.get b "modified") -. Jv.to_float (Jv.get a "modified") in
          if Float.is_nan d || d = 0. then 0 else if d < 0. then -1 else 1) (Jv.to_list Fun.id others) in
      let* id = match others with
        | first :: _ when not (Jv.is_none (Jv.get first "id")) -> ok (id_of first)
        | _ -> Project.create (Jv.of_string "My project") [] in
      open_project id;
      ok ()
    end
  end

let show () =
  ignore (render_list ());
  ignore (Jv.call (El.to_jv (el "projects-dialog")) "showModal" [||])

(* Another bundle or engine for the project: the page opens again with it,
   and says why *)
let reopen_with set why : unit Fut.or_error =
  if !leaving then ok ()
  else begin
    leaving := true;
    save_edits ();
    let t = project_ml () in
    let* () = set t in
    let* () = Project.flush t in
    session_set "texpresso.notice" why;
    reload ();
    ok ()
  end
let use_bundle name why = reopen_with (fun t -> Project.set_bundle t name) why
let use_engine name why = reopen_with (fun t -> Project.set_engine t name) why

let current_project () =
  let t = project_ml () in
  Jv.obj [| "id", Jv.of_jstr t.id; "name", Jv.of_jstr t.name; "share", t.share |]

let setup () =
  Dom.on' (el "project") Ev.click (fun _ -> show ());
  Dom.on' (el "projects-new") Ev.click (fun _ -> El.click (el "new-project"));
  Ev.listen (Ev.Type.void (v "hashchange")) (fun _ ->
      let params = hash_params () in
      let id = Jv.call params "get" [| Jv.of_string "project" |] in
      let join = Jv.to_bool (Jv.call params "has" [| Jv.of_string "join" |]) in
      (* A link to a shared project: see the start *)
      if not (!leaving || (not join && (not (Js.truthy id) || Jv.strict_equal id (Jv.of_jstr (project_ml ()).id))))
      then begin
        leaving := true;
        save_edits ();
        ignore (Fut.map (fun _ -> reload ()) (Project.flush (project_ml ())))
      end) (Window.as_target G.window) |> ignore;
  Dom.on' (el "new-project") Ev.click (fun _ ->
      match prompt "Name of the new project:" (v "Untitled") with
      | Some name when not (Jstr.is_empty name) ->
        ignore (Fut.map (function Ok id -> open_project id | Error _ -> ()) (Project.create (Jv.of_jstr name) []))
      | _ -> ());
  Dom.on' (el "rename-project") Ev.click (fun _ -> ignore (rename (current_project ())));
  Dom.on' (el "delete-project") Ev.click (fun _ -> ignore (delete (current_project ())))

let exports =
  let promise f = Fut.to_promise ~ok:(fun () -> Jv.undefined) (Sync.guard f) in
  Jv.obj [|
    "setup", Jv.callback ~arity:1 (fun _ -> setup (); Jv.undefined);
    "renderProjects", Jv.callback ~arity:1 (fun _ -> render_projects (); Jv.undefined);
    "showProjects", Jv.callback ~arity:1 (fun _ -> show (); Jv.undefined);
    "duplicateProject", Jv.callback ~arity:1 (fun p -> promise (fun () -> duplicate p));
    "openProject", Jv.callback ~arity:1 (fun id -> open_project (str id); Jv.undefined);
    "useBundle", Jv.callback ~arity:2 (fun n why -> promise (fun () -> use_bundle (str n) (str why)));
    "useEngine", Jv.callback ~arity:2 (fun n why -> promise (fun () -> use_engine n (str why)));
    "bundleTitle", Jv.callback ~arity:1 (fun n -> Jv.of_jstr (bundle_title (str n)));
    "currentProject", Jv.callback ~arity:1 (fun _ -> current_project ());
  |]
