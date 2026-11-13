(* (A port of a section of the script of index.html.) *)

open Brr
open App

let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok

let ago = lazy (Relative_time.create ~numeric:"auto" ())
let now = Js_date.now

let edited_ago time =
  let s = (time -. now ()) /. 1000. in
  let units = [ "year", 31536000.; "month", 2592000.; "week", 604800.; "day", 86400.; "hour", 3600.; "minute", 60. ] in
  match List.find_opt (fun (_, n) -> Float.abs s >= n) units with
  | Some (unit, n) -> Relative_time.format (Lazy.force ago) (Js.round (s /. n)) unit
  | None -> v "just now"

let prompt message default = Option.map Jstr.trim (Dom_more.prompt (v message) default)
let confirm = Dom_more.confirm

(* The records of the projects (Project.list) *)
module V = Idb.Value
let id_of p = V.text (V.get p "id")
let name_of p = V.text (V.get p "name")
let is_current p = V.equal (V.get p "id") (V.of_jstr (project ()).id)
let modified p = V.to_float (V.get p "modified")
(* (Collab_protocol.Share of a record: { room, key }, if truthy) *)
let share_of x : Collab_protocol.Share.t option =
  if V.truthy x then Some { room = V.text (V.get x "room"); key = V.text (V.get x "key") } else None

let open_project id =
  let params = hash_params () in
  Address.params_set params "project" id;
  Address.set_hash (Jstr.append (v "#") (Uri.Params.to_jstr params)) (* see hashchange *)

(* A shared project, from its link (or the code after #join=): pasted, as
   the installed app has no address bar; or a link the system opened in the
   app (launchQueue, see launch_handler in manifest.webmanifest) *)
let join_of text =
  let text = Jstr.trim text in
  let code = match Js.exec (Js.re {|[#&]join=([^&]+)|}) text with
    | Some m -> Option.get (Js.group m 1)
    | None -> text in
  let code = match Uri.decode_component code with Ok c -> c | Error e -> Js_error.raise e in
  if Option.is_some (Collab.parse_join code) then Some code else None
let join code = Address.set_hash (Jstr.append (v "#join=") code) (* see hashchange *)
let ask_join () =
  match prompt "Paste the link of the shared project:" Jstr.empty with
  | None -> ()
  | Some text ->
    match join_of text with
    | Some code -> join code
    | None -> notify ~is_error:true (v "This is not the link of a shared project: it ends with #join= and a code.")

let rec render_projects () =
  let p = project () in
  Dom.set_text (el "project-name") p.name;
  Document.set_title G.document (Jstr.append p.name (v " — TeXpresso"));
  if Dom_more.is_open (el "projects-dialog") then ignore (render_list ())

and render_list () : unit Fut.or_error =
  let* list = Project.list () in
  let t = project () in
  let current p = if V.equal (V.get p "id") (V.of_jstr t.id) then 1. else 0. in
  let cmp a b =
    let d = current b -. current a in
    let d = if d <> 0. then d else modified b -. modified a in
    if Float.is_nan d || d = 0. then 0 else if d < 0. then -1 else 1 in
  let list = List.stable_sort cmp list in
  let list =
    if List.exists is_current list then list
    else V.obj [| "id", V.of_jstr t.id; "name", V.of_jstr t.name; "engine", V.of_jstr t.engine; "modified", V.of_float (now ()) |]
         :: list in
  let type_ = El.Prop.jstr (v "type") and class_name = El.Prop.jstr (v "className") in
  El.set_children (el "projects-list") (List.map (fun p ->
      let li = Dom.el "li" and current = is_current p in
      El.set_class (v "current") current li;
      let open_ = Dom.el "button" in
      El.set_prop type_ (v "button") open_;
      El.set_prop class_name (v "open") open_;
      (* (textContent = name: null or undefined, nothing) *)
      Dom.set_text open_ (let name = V.get p "name" in if V.is_none name then Jstr.empty else V.text name);
      El.set_prop El.Prop.title (if current then v "The project open" else Jstr.append (v "Open ") (name_of p)) open_;
      let info = Dom.el "small" in
      let engine =
        let title = Option.bind (V.string (V.get p "engine")) Config.engine_title in
        match title with
        | Some t -> Some t
        | None -> Config.engine_title (v "xetex") in
      let parts = [ (if current then Some (v "open") else None); engine;
                    Some (Jstr.append (v "edited ") (edited_ago (modified p)));
                    (if V.truthy (V.get p "share") then Some (v "shared") else None) ] in
      (* (the parts there, not empty) *)
      Dom.set_text info (Jstr.concat ~sep:(v " · ")
                           (List.filter_map (function Some s when not (Jstr.is_empty s) -> Some s | _ -> None) parts));
      El.append_children open_ [ info ];
      if not current then Dom.on' open_ Ev.click (fun _ -> open_project (id_of p));
      let actions = Dom.el "span" in
      El.set_prop class_name (v "actions") actions;
      List.iter (fun (label, run) ->
          let b = Dom.el "button" in
          El.set_prop type_ (v "button") b;
          Dom.set_text b (v label);
          El.set_prop El.Prop.title (Jstr.concat [ v label; v " "; name_of p ]) b;
          Dom.on' b Ev.click (fun _ -> run p);
          El.append_children actions [ b ])
        [ "Rename", (fun p -> ignore (rename p)); "Duplicate", (fun p -> ignore (duplicate p));
          "Delete", (fun p -> ignore (delete p)) ];
      El.append_children li [ open_; actions ];
      li) list);
  ok ()

and rename p : unit Fut.or_error =
  match prompt "New name of the project:" (name_of p) with
  | Some name when not (Jstr.is_empty name) && not (Js.Str.equal name (name_of p)) ->
    let* () =
      if is_current p then begin
        let* () = Project.set_name (project ()) name in
        Option.iter (fun sh -> Collab.set_name sh name) (shared ());
        ok ()
      end else Project.set_name_of (id_of p) name in
    render_projects ();
    render_list ()
  | _ -> ok ()

and duplicate p : unit Fut.or_error =
  match prompt "Name of the copy:" (Jstr.append (name_of p) (v " (copy)")) with
  | Some name when not (Jstr.is_empty name) ->
    let* () = if is_current p then (save_edits (); Project.flush (project ())) else ok () in
    let* id = Project.copy (id_of p) name in
    Option.iter open_project id;
    ok ()
  | _ -> ok ()

and delete p : unit Fut.or_error =
  if not (confirm (Jstr.concat [ v "Delete the project \""; name_of p; v "\" and all its files? This cannot be undone." ]))
  then ok ()
  else begin
    Local_storage.remove_item (Jstr.to_string (ai_conversation_key (id_of p)));
    let forget share = match share_of share with
      | Some share -> Fut.map (fun () -> Ok ()) (Collab.forget_share share) | None -> ok () in
    if not (is_current p) then begin
      let* () = forget (V.get p "share") in
      let* () = Project.delete_project (id_of p) in
      render_list ()
    end else begin
      let t = project () in
      Project.discard t;
      let* () = match shared () with Some sh -> Fut_result.guard (fun () -> Collab.clear sh) | None -> ok () in
      set_shared None;
      let* () = forget (Option.value t.share ~default:V.null) in
      let* () = Project.delete_project t.id in
      let* others = Project.list () in
      let others = List.stable_sort (fun a b ->
          let d = modified b -. modified a in
          if Float.is_nan d || d = 0. then 0 else if d < 0. then -1 else 1) others in
      let* id = match others with
        | first :: _ when not (V.is_none (V.get first "id")) -> ok (id_of first)
        | _ -> Project.create (Jstr.v "My project") [] in
      open_project id;
      ok ()
    end
  end

(* (the settings of this project, at the top of the dialog: App_settings) *)
let on_show = ref (fun () -> ())

let show () =
  ignore (render_list ());
  !on_show ();
  (* (Share: as the button of the header, when there is one) *)
  El.set_prop El.Prop.hidden (El.prop El.Prop.hidden (el "share")) (el "project-share");
  (* (the links, as the buttons of the bar of the files say them) *)
  let links = Dom.query_all (el "project-links") "button" in
  let offered = List.filter_map (fun b ->
      let link = Option.map (fun id -> el (Jstr.to_string id)) (Dom.data b "link") in
      let hidden = match link with Some l -> El.prop El.Prop.hidden l | None -> true in
      El.set_prop El.Prop.hidden hidden b;
      Option.iter (fun l ->
          El.set_at (v "aria-pressed") (Some (Option.value (El.at (v "aria-pressed") l) ~default:(v "false"))) b) link;
      if hidden then None else Some b) links in
  El.set_prop El.Prop.hidden (List.is_empty offered) (el "project-links");
  Dom_more.show_modal (el "projects-dialog")

(* Another bundle or engine for the project: the page opens again with it,
   and says why *)
let reopen_with set why : unit Fut.or_error =
  if !leaving then ok ()
  else begin
    leaving := true;
    save_edits ();
    let t = project () in
    let* () = set t in
    let* () = Project.flush t in
    session_set "texpresso.notice" why;
    reload ();
    ok ()
  end
let use_bundle name why = reopen_with (fun t -> Project.set_bundle t name) why
let use_engine name why = reopen_with (fun t -> Project.set_engine t name) why

let current_project () =
  let t = project () in
  V.obj [| "id", V.of_jstr t.id; "name", V.of_jstr t.name; "share", Option.value t.share ~default:V.null |]

let setup () =
  Dom.on' (el "project") Ev.click (fun _ -> show ());
  Dom.on' (el "projects-new") Ev.click (fun _ -> El.click (el "new-project"));
  Dom.on' (el "projects-join") Ev.click (fun _ -> ask_join ());
  List.iter (fun b ->
      Dom.on' b Ev.click (fun _ ->
          Dom_more.close_with (el "projects-dialog") Jstr.empty;
          Option.iter (fun id -> El.click (el (Jstr.to_string id))) (Dom.data b "link")))
    (Dom.query_all (el "project-links") "button");
  Dom.on' (el "project-share") Ev.click (fun _ ->
      Dom_more.close_with (el "projects-dialog") Jstr.empty;
      El.click (el "share"));
  Pwa.on_launch (function
      | Some url -> (match join_of url with Some code -> join code | None -> ())
      | None -> ());
  Ev.listen (Ev.Type.void (v "hashchange")) (fun _ ->
      let params = hash_params () in
      let id = Uri.Params.find (v "project") params in
      let join = Uri.Params.mem (v "join") params in
      let same = match id with
        | Some id -> Jstr.is_empty id || Js.Str.equal id (project ()).id
        | None -> true in
      (* A link to a shared project: see the start *)
      if not (!leaving || (not join && same))
      then begin
        leaving := true;
        save_edits ();
        ignore (Fut.map (fun _ -> reload ()) (Project.flush (project ())))
      end) (Window.as_target G.window) |> ignore;
  Dom.on' (el "new-project") Ev.click (fun _ ->
      match prompt "Name of the new project:" (v "Untitled") with
      | Some name when not (Jstr.is_empty name) ->
        ignore (Fut.map (function Ok id -> open_project id | Error _ -> ()) (Project.create name []))
      | _ -> ());
  Dom.on' (el "rename-project") Ev.click (fun _ -> ignore (rename (current_project ())));
  Dom.on' (el "delete-project") Ev.click (fun _ -> ignore (delete (current_project ())))
