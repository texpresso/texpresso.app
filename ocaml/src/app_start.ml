(* (A port of sections of the script of index.html.) *)

open Brr
open App

let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok

(* The project in the address (#project=id), else the one used last. A
   link to a shared project (#join=room.key) opens the project of this
   room, or a new one that gets its files from the other peers. *)
let welcomed = "texpresso.welcomed"

module V = Idb.Value
let hidden = El.Prop.hidden

(* The project opened (App.the_project), the outputs it keeps, its bundle
   and engine *)
let open_project () : unit Fut.or_error =
  let join = Collab.parse_join (Option.value ~default:Jstr.empty (Uri.Params.find (v "join") (hash_params ()))) in
  (* A newer version of the app waits for the tabs of the former one to
     close the database (see on_blocked in project.ml) *)
  Project.on_blocked (fun () ->
      Dom.set_text (el "lock-message") (v "TeXpresso was updated: close its other tabs, which still run the \
                                          former version, to open it here.");
      El.set_prop hidden true (el "lock-claim");
      El.set_prop hidden false (el "lock"));
  let* () =
    Fut.map (fun r -> first_visit := (match r with Ok b -> b | Error _ -> false); Ok ())
      (Fut_result.guard (fun () ->
           if Option.is_some join || Uri.Params.mem (v "arxiv") (hash_params ()) then ok false
           else if (match Local_storage.get_item_exn welcomed with Some s -> not (Jstr.is_empty s) | None -> false)
           then ok false
           else let* list = Project.list () in ok (List.is_empty list))) in
  let* id =
    match join with
    | Some { room; key } ->
      let* list = Project.list () in
      let found = List.find_opt (fun p ->
          let share = V.get p "share" in
          V.equal (if V.is_none share then V.undefined else V.get share "room") (V.of_jstr room))
          list in
      (match Option.map (fun p -> V.get p "id") found with
       | Some id when not (V.is_none id) -> ok (Some (V.to_jstr id))
       | _ ->
         let share = V.obj [| "room", V.of_jstr room; "key", V.of_jstr key |] in
         let* id = Project.create ~share (v "Shared project") [] in ok (Some id))
    | None -> ok (Uri.Params.find (v "project") (hash_params ())) in
  let* t = Project.open_ (match id with Some id when not (Jstr.is_empty id) -> Some id | _ -> None) in
  the_project := Some t;
  El.set_prop hidden true (el "lock");
  El.set_prop hidden false (el "lock-claim");
  (* Files written by TeX kept for the next visit (see the outputs pane) *)
  let* kept = Project.kept (Project.id t) in
  let params = hash_params () in
  if not (Option.equal Js.Str.equal (Uri.Params.find (v "project") params) (Some (Project.id t)))
  || Uri.Params.mem (v "join") params then begin
    Address.params_delete params "join";
    Address.params_set params "project" (Project.id t);
    Address.replace (Jstr.append (v "#") (Uri.Params.to_jstr params))
  end;
  (* The bundle of TeX Live files of the project (see config.js), or the
     default one when this version of the app does not have it *)
  let bundle = match Config.bundle (Project.bundle t) with Some b -> Some b | None -> Config.bundle (Config.default_bundle ()) in
  (* Its engine: LuaLaTeX with a bundle that has its format, XeLaTeX
     otherwise *)
  let has_luatex = match bundle with
    | Some { luatex_format = Some f; _ } -> f <> ""
    | Some _ -> false
    | None -> Js_error.throw (v "no bundle") in
  let engines = List.filter (fun name -> not (Js.Str.equal name (v "luatex")) || has_luatex) (engine_names ()) in
  let engine = if List.exists (Js.Str.equal (Project.engine t)) engines then Project.engine t else v "xetex" in
  (* The engine its main file asks for, "% !TEX program = lualatex": that
     of the project from now on (said at the start) *)
  let asked = Option.bind (Project.main t) (fun main ->
      Option.bind (Project.file t main) (fun data ->
          Option.map (fun e -> main, e) (App_engine.magic_engine (Js.decode data)))) in
  let* engine = match asked with
    | Some (main, e) when not (Js.Str.equal e engine) && List.exists (Js.Str.equal e) engines ->
      let* () = Project.set_engine t e in
      session_set "texpresso.notice"
        (Jstr.concat [ main; v " asks for "; engine_title e; v " (% !TEX program): it is compiled with it. Without the line, the engine menu chooses." ]);
      ok e
    | _ -> ok engine in
  the_kept := Some kept;
  the_bundle := bundle;
  the_engines := engines;
  the_engine := engine;
  ok ()

(* The settings of this browser, applied to the page *)
let apply_settings () = El.set_class (v "swap") (Settings.get (settings ()) Settings.swap) (Document.body G.document)

(* Crash reports (see crashes.ml), unless turned off in the settings *)
let setup_crashes () =
  match Config.crash_url () with
  | None -> ()
  | Some url ->
    let report = Crashes.setup ~url:(Jstr.to_string url) ~version:(Jstr.to_string (Config.version ()))
        ~bundle:(fun () -> v (bundle ()).name)
        ~enabled:(fun () -> Settings.get (settings ()) Settings.crashes) in
    App.report_crash := report

(* The welcome of a first visit: what TeXpresso is, and how to start: the
   example (already open, compiling behind), a new document, or one's
   own files. Once per browser. *)
let blank = {|\documentclass{article}

\title{Untitled}
\author{}

\begin{document}
\maketitle

\end{document}
|}
let welcome () =
  Local_storage.set_item welcomed (v "1");
  if !first_visit then begin
    let dialog = el "welcome-dialog" in
    Fut.await (Dialog.run dialog) (fun r ->
        if Js.Str.equal r (v "blank") then
          ignore (Fut.map (function Ok id -> App_projects.open_project id | Error _ -> ())
                    (Project.create (v "Untitled") [ v "main.tex", V.of_bytes (Js.encode (v blank)) ])))
  end

let on el_id typ f = Dom.on' (el el_id) (Ev.Type.void (v typ)) f

(* A shared project gets its files from its document, a new one from the
   example *)
let start () : unit Fut.or_error =
  on "welcome-open" "click" (fun _ ->
      Dom_more.close_with (el "welcome-dialog") (v "open");
      App_files.replace_example := true;
      El.click (el "upload-input"));
  on "upload-input" "cancel" (fun _ -> App_files.replace_example := false);
  let shared = match Project.share (project ()) with Some s -> V.truthy s | None -> false in
  let* () =
    if shared && App_lock.held () then App_sharing.start_shared ()
    else if not shared then App_sharing.seed ()
    else ok () in
  welcome ();
  App_sharing.render_share ();
  App_projects.render_projects ();
  App_files.render_main_select ();
  App_runs.render_outputs ();
  App_slides.update_slides ();
  let t = project () in
  let meta_open = Project.meta_path t "open" in
  let first = List.find_opt Option.is_some [ meta_open; Project.main t; List.nth_opt (Project.paths t) 0 ] in
  App_views.open_file (Option.join first) None None;
  App_compile.start_worker ();
  (try
     let session = Brr_io.Storage.session G.window in
     let why = Brr_io.Storage.get_item session (v "texpresso.notice") in
     Brr_io.Storage.remove_item session (v "texpresso.notice");
     match why with Some why when not (Jstr.is_empty why) -> notify why | _ -> ()
   with Js_error.Error _ -> ());
  let bundle = (bundle ()) in
  if not (Js.Str.equal (v bundle.name) (Project.bundle t)) then
    notify ~is_error:true (Jstr.concat [ v "This project used "; Project.bundle t;
                                         v ", which this version of the app does not have: it is compiled with ";
                                         v bundle.title; v "." ]);
  (* An installable app (manifest.webmanifest) that works offline (sw.js) *)
  Pwa.register_service_worker "sw.js" ~on_error:(fun err -> Console.warn [ v "service worker:"; err ]);
  let install_prompt = ref None in
  Pwa.on_offer (fun offer ->
      install_prompt := Some offer;
      El.set_prop hidden false (el "install"));
  on "install" "click" (fun _ ->
      El.set_prop hidden true (el "install");
      ignore (Fut.map (function Ok () -> install_prompt := None | Error _ -> ()) (Pwa.prompt !install_prompt)));
  ignore (Ev.listen (Ev.Type.void (v "appinstalled")) (fun _ -> El.set_prop hidden true (el "install"))
            (Window.as_target G.window));
  ok ()

let is_hidden id = El.prop hidden (el id)
let warn what err = Console.warn [ v what; err ]

(* The links of the project, to a GitHub repository and to a folder (on
   disk, or of Dropbox), restored; the main file, the run button *)
let links () : unit Fut.or_error =
  let id = Project.id (project ()) in
  let* () =
    if is_hidden "lock" && Option.is_some (Config.github ()) then begin
      El.set_prop hidden false (el "link-github");
      Fut.map (function Ok () -> Ok () | Error err -> warn "github:" err; Ok ())
        (Fut_result.guard (fun () ->
             let* link = Project.state ("github:" ^ Jstr.to_string id) in
             match link with
             | Some link when V.truthy link ->
               App_github.start (Json_value.to_json (Idb.Value.to_json link));
               ignore (App_github.refresh ~remote:true ());
               ok ()
             | _ -> ok ()))
    end
    else ok () in
  (* (the bibliography from Zotero: made again if the library changed) *)
  let* () =
    Fut.map (function Ok () -> Ok () | Error err -> warn "zotero:" err; Ok ())
      (Fut_result.guard (fun () ->
           let* link = Project.state ("zotero:" ^ Jstr.to_string id) in
           App_zotero.start (match link with
               | Some link when V.truthy link -> Json_value.to_json (Idb.Value.to_json link)
               | _ -> Json_value.to_json Json_value.null);
           if App_zotero.linked () then ignore (App_zotero.refresh ());
           ok ())) in
  let* () =
    if is_hidden "lock" then begin
      if Folder.folder_supported () then El.set_prop hidden false (el "link-folder")
      else begin
        (* Shown greyed, to say why it is not there (a click on a greyed
           button tells it too, for touch screens) *)
        let button = el "link-folder" in
        El.set_prop hidden false button;
        El.set_class (v "unavailable") true button;
        El.set_at (v "aria-disabled") (Some (v "true")) button;
        El.set_prop El.Prop.title (v App_folder.unavailable) button
      end;
      let dropbox_available () =
        match Config.dropbox () with Some { app_key = Some k; _ } -> not (Jstr.is_empty k) | _ -> false in
      El.set_prop hidden (not (dropbox_available ())) (el "link-dropbox");
      Fut.map (function Ok () -> Ok () | Error err -> warn "sync:" err; Ok ())
        (Fut_result.guard (fun () ->
             let* link = Project.folder id in
             match link with
             | Some link when V.truthy link
                             && (if V.equal (V.get link "kind") (V.of_jstr (v "dropbox")) then dropbox_available ()
                                 else Folder.folder_supported ()) ->
               App_folder.start_folder link
             | _ -> ok ()))
    end
    else ok () in
  let main = el "main" in
  on "main" "change" (fun _ ->
      let value = El.prop El.Prop.value main in
      Project.set_main (project ()) (if Jstr.is_empty value then None else Some value));
  on "run" "click" (fun _ -> App_compile.rebuild ());
  ok ()
