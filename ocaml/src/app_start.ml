(* The start of the main thread: the state of the document shown in the
   header, the messages about what the user did, the settings of this
   browser, the project opened (from the address, a link to a shared
   project, or the one used last), its bundle and engine, crash reports.
   And the end of the script: the welcome of a first visit, the start, an
   installable app, the links of the project to GitHub and to a folder.

   (A port of sections of the script of index.html.) *)

open Brr
open App

let ( let* ) = Sync.( let* )
let ok = Sync.ok

let set_timeout f ms = Jv.call Jv.global "setTimeout" [| Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined); Jv.of_int ms |]
let clear_timeout t = ignore (Jv.call Jv.global "clearTimeout" [| t |])

(* The state of the document, as a mark that changes only when the state
   lasts, not at every keystroke: compiling shows after a second, errors
   after a moment (the time to finish typing a command), success at once.
   The details are its tooltip. *)
let mark = function "busy" -> "⋯" | "ok" -> "✓" | _ -> "✕"
let mark_delay = function "busy" -> 1000 | "error" -> 1500 | _ -> 0
let mark_state = ref "busy"
let mark_timer = ref Jv.null
let set_status state text =
  let status = el "status" in
  Dom.set_prop status "title" text;
  El.set_at (v "aria-label") (Some (str text)) status;
  clear_timeout !mark_timer;
  if state <> !mark_state then begin
    let show () =
      mark_state := state;
      Dom.set_text status (v (mark state));
      Dom.set_prop status "className" (Jv.of_string state) in
    if mark_delay state <> 0 then mark_timer := set_timeout show (mark_delay state)
    else show ()
  end

(* Messages about what the user did: shown for a while, then faded out *)
let notice_timer = ref Jv.null
let notify ?(is_error = false) text =
  let notice = el "notice" in
  Dom.set_text notice text;
  El.set_class (v "error") is_error notice;
  El.set_class (v "shown") true notice;
  clear_timeout !notice_timer;
  notice_timer := set_timeout (fun () -> El.set_class (v "shown") false notice) (if is_error then 8000 else 4000)

(* Settings of this browser (the ⚙ dialog): the place of the cursor in the
   preview (null until set: shown with the tags, see showCursor), the
   preview on the left, Vim keys, the theme (auto follows the system),
   crash reports, the topics open in the dialog, AI assistance (off
   until enabled; its provider, and the model chosen for each provider:
   see ai.ml, which keeps the keys) *)
let settings_key = "texpresso.settings"
let settings = lazy (
  let s = Jv.obj [|
      "cursor", Jv.null; "swap", Jv.false'; "vim", Jv.false'; "theme", Jv.of_string "auto"; "darkPages", Jv.true';
      "crashes", Jv.true'; "lowPower", Jv.false'; "open", Jv.of_list Jv.of_string [ "editor" ];
      "ai", Jv.obj [| "enabled", Jv.false'; "provider", Jv.of_string (List.hd Ai.providers).id; "models", Jv.obj [||] |] |] in
  (try
     let saved = match Jv.call (Dom.storage ()) "getItem" [| Jv.of_string settings_key |] with
       | s when Jv.is_null s -> Jv.null
       | s -> Jv.call Dom.json "parse" [| s |] in
     ignore (Jv.call (Jv.get Jv.global "Object") "assign" [| s; if Jv.is_none saved then Jv.obj [||] else saved |])
   with Jv.Error _ -> ());
  s)
let save_settings () =
  try ignore (Jv.call (Dom.storage ()) "setItem"
                [| Jv.of_string settings_key; Jv.call Dom.json "stringify" [| Lazy.force settings |] |])
  with Jv.Error _ -> ()
let system_dark = lazy (Jv.call Jv.global "matchMedia" [| Jv.of_string "(prefers-color-scheme: dark)" |])
let is_dark () =
  let theme = Jv.get (Lazy.force settings) "theme" in
  Jv.strict_equal theme (Jv.of_string "dark")
  || (Jv.strict_equal theme (Jv.of_string "auto") && Js.truthy (Jv.get (Lazy.force system_dark) "matches"))

(* The project in the address (#project=id), else the one used last. A
   link to a shared project (#join=room.key) opens the project of this
   room, or a new one that gets its files from the other peers. *)
let welcomed = "texpresso.welcomed"
(* A first visit: no project yet, not by a link (see the welcome) *)
let first_visit = ref false

let param params k = Jv.call params "get" [| Jv.of_string k |]

(* { project, kept, bundle, engines, engine } *)
let open_project () : Jv.t Fut.or_error =
  let join = Collab.parse_join (param (hash_params ()) "join") in
  (* A newer version of the app waits for the tabs of the former one to
     close the database (see on_blocked in project.ml) *)
  Project.on_blocked (fun () ->
      Dom.set_text (el "lock-message") (v "TeXpresso was updated: close its other tabs, which still run the \
                                          former version, to open it here.");
      Dom.set_prop (el "lock-claim") "hidden" Jv.true';
      Dom.set_prop (el "lock") "hidden" Jv.false');
  let* () =
    Fut.map (fun r -> first_visit := (match r with Ok b -> b | Error _ -> false); Ok ())
      (Sync.guard (fun () ->
           if Js.truthy join then ok false
           else if Js.truthy (Jv.call (Dom.storage ()) "getItem" [| Jv.of_string welcomed |]) then ok false
           else let* list = Project.list () in ok (Jv.Jarray.length list = 0))) in
  let* id =
    if Js.truthy join then
      let* list = Project.list () in
      let room = Jv.get join "room" in
      let found = List.find_opt (fun p ->
          let share = Jv.get p "share" in
          Jv.strict_equal (if Jv.is_none share then Jv.undefined else Jv.get share "room") room)
          (Jv.to_list Fun.id list) in
      match Option.map (fun p -> Jv.get p "id") found with
      | Some id when not (Jv.is_none id) -> ok id
      | _ -> let* id = Project.create ~share:join (Jv.of_string "Shared project") [] in ok (Jv.of_jstr id)
    else ok (param (hash_params ()) "project") in
  let* t = Project.open_ (if Jv.is_undefined id then Jv.null else id) in
  let project = Project.to_js t in
  Dom.set_prop (el "lock") "hidden" Jv.true';
  Dom.set_prop (el "lock-claim") "hidden" Jv.false';
  (* Files written by TeX kept for the next visit (see the outputs pane) *)
  let* kept = Project.outputs t.id in
  let kept = if Jv.is_none kept then Jv.obj [| "keep", Jv.obj [||]; "files", Jv.obj [||]; "over", Jv.obj [||] |] else kept in
  if Jv.is_none (Jv.get kept "over") then Jv.set kept "over" (Jv.obj [||]);
  let params = hash_params () in
  if not (Jv.strict_equal (param params "project") (Jv.of_jstr t.id))
  || Js.truthy (Jv.call params "has" [| Jv.of_string "join" |]) then begin
    ignore (Jv.call params "delete" [| Jv.of_string "join" |]);
    ignore (Jv.call params "set" [| Jv.of_string "project"; Jv.of_jstr t.id |]);
    ignore (Jv.call (Jv.get Jv.global "history") "replaceState"
              [| Jv.null; Jv.of_string ""; Jv.of_jstr (Jstr.append (v "#") (str params)) |])
  end;
  (* The bundle of TeX Live files of the project (see config.js), or the
     default one when this version of the app does not have it *)
  let bundles = Config.get "BUNDLES" in
  let bundle = Jv.call bundles "get" [| Jv.get project "bundle" |] in
  let bundle = if Jv.is_none bundle then Jv.call bundles "get" [| Config.get "DEFAULT_BUNDLE" |] else bundle in
  (* Its engine: LuaLaTeX with a bundle that has its format, XeLaTeX
     otherwise *)
  let names = Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from"
                                   [| Jv.call (Config.get "ENGINES") "keys" [||] |]) in
  let engines = List.filter (fun name ->
      not (Jv.strict_equal name (Jv.of_string "luatex")) || Js.truthy (Jv.get bundle "luatexFormat")) names in
  let asked = Jv.get project "engine" in
  let engine = if List.exists (Jv.strict_equal asked) engines then asked else Jv.of_string "xetex" in
  ok (Jv.obj [| "project", project; "kept", kept; "bundle", bundle;
                "engines", Jv.of_list Fun.id engines; "engine", engine |])

(* Crash reports (see crashes.ml), unless turned off in the settings *)
let report_crash = ref (fun _ _ _ -> ())
let setup_crashes () =
  let url = Config.get "CRASH_URL" in
  if Js.truthy url then begin
    let backend () =
      if Js.truthy (Jv.get App_compile.exports "ready") then
        Jv.of_string (if Js.truthy (Jv.get App_compile.exports "incremental") then "jspi" else "sync")
      else Jv.null in
    let report = Crashes.setup ~url:(Jv.to_string url) ~version:(Jv.to_string (Jv.call Jv.global "String" [| Config.get "VERSION" |]))
        ~bundle:(fun () -> str (Jv.get (get "bundle") "name")) ~backend
        ~enabled:(fun () -> Js.truthy (Jv.get (Lazy.force settings) "crashes")) in
    report_crash := report
  end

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
  (try ignore (Jv.call (Dom.storage ()) "setItem" [| Jv.of_string welcomed; Jv.of_string "1" |]) with Jv.Error _ -> ());
  if !first_visit then begin
    let dialog = El.to_jv (el "welcome-dialog") in
    ignore (Jv.call dialog "addEventListener" [| Jv.of_string "close"; Jv.callback ~arity:1 (fun _ ->
        if Jv.strict_equal (Jv.get dialog "returnValue") (Jv.of_string "blank") then
          ignore (Fut.map (function Ok id -> App_projects.open_project id | Error _ -> ())
                    (Project.create (Jv.of_string "Untitled")
                       [ v "main.tex", Jv.call (Jv.new' (Jv.get Jv.global "TextEncoder") [||]) "encode" [| Jv.of_string blank |] ]));
        Jv.undefined); Jv.obj [| "once", Jv.true' |] |]);
    ignore (Jv.call dialog "showModal" [||])
  end

let on el_id typ f =
  ignore (Jv.call (El.to_jv (el el_id)) "addEventListener"
            [| Jv.of_string typ; Jv.callback ~arity:1 (fun e -> f e; Jv.undefined) |])

(* A shared project gets its files from its document, a new one from the
   example *)
let start () : unit Fut.or_error =
  on "welcome-open" "click" (fun _ ->
      ignore (Jv.call (El.to_jv (el "welcome-dialog")) "close" [| Jv.of_string "open" |]);
      App_files.replace_example := true;
      El.click (el "upload-input"));
  on "upload-input" "cancel" (fun _ -> App_files.replace_example := false);
  let project = project () in
  let share = Jv.get project "share" in
  let* () =
    if Js.truthy share && App_lock.held () then App_sharing.start_shared ()
    else if not (Js.truthy share) then App_sharing.seed ()
    else ok () in
  welcome ();
  App_sharing.render_share ();
  App_projects.render_projects ();
  App_files.render_main_select ();
  App_runs.render_outputs ();
  App_slides.update_slides ();
  let t = project_ml () in
  let first = List.find_opt (fun x -> not (Jv.is_none x))
      [ Jv.get t.meta "open"; Jv.get project "main"; Jv.Jarray.get (Jv.call project "paths" [||]) 0 ] in
  ignore (call "openFile" [| Option.value first ~default:Jv.null |]);
  App_compile.start_worker ();
  (try
     let session = Jv.get Jv.global "sessionStorage" in
     let why = Jv.call session "getItem" [| Jv.of_string "texpresso.notice" |] in
     ignore (Jv.call session "removeItem" [| Jv.of_string "texpresso.notice" |]);
     if Js.truthy why then notify (Jv.to_jstr why)
   with Jv.Error _ -> ());
  let bundle = get "bundle" in
  if not (Jv.strict_equal (Jv.get bundle "name") (Jv.get project "bundle")) then
    notify ~is_error:true (Jstr.concat [ v "This project used "; str (Jv.get project "bundle");
                                         v ", which this version of the app does not have: it is compiled with ";
                                         str (Jv.get bundle "title"); v "." ]);
  (* An installable app (manifest.webmanifest) that works offline (sw.js) *)
  let sw = Jv.get (Jv.get Jv.global "navigator") "serviceWorker" in
  if not (Jv.is_none sw) then
    ignore (Jv.call (Jv.call sw "register" [| Jv.of_string "sw.js" |]) "catch" [| Jv.callback ~arity:1 (fun err ->
        Console.warn [ Jv.of_string "service worker:"; err ]; Jv.undefined) |]);
  let install_prompt = ref Jv.null in
  let window = Jv.global in
  ignore (Jv.call window "addEventListener" [| Jv.of_string "beforeinstallprompt"; Jv.callback ~arity:1 (fun e ->
      ignore (Jv.call e "preventDefault" [||]);
      install_prompt := e;
      Dom.set_prop (el "install") "hidden" Jv.false';
      Jv.undefined) |]);
  on "install" "click" (fun _ ->
      Dom.set_prop (el "install") "hidden" Jv.true';
      let p = !install_prompt in
      let r = if Jv.is_none p then Jv.undefined else Jv.call p "prompt" [||] in
      ignore (Fut.map (function Ok _ -> install_prompt := Jv.null | Error _ -> ()) (Fut.of_promise ~ok:Fun.id (Jv.call (Jv.get Jv.global "Promise") "resolve" [| r |]))));
  ignore (Jv.call window "addEventListener" [| Jv.of_string "appinstalled"; Jv.callback ~arity:1 (fun _ ->
      Dom.set_prop (el "install") "hidden" Jv.true'; Jv.undefined) |]);
  ok ()

let hidden id = Js.truthy (Dom.get_prop (el id) "hidden")
let warn what err = Console.warn [ Jv.of_string what; err ]

(* The links of the project, to a GitHub repository and to a folder (on
   disk, or of Dropbox), restored; the main file, the run button *)
let links () : unit Fut.or_error =
  let id = (project_ml ()).id in
  let* () =
    if hidden "lock" && not (Jv.is_null (Config.get "GITHUB")) then begin
      Dom.set_prop (el "link-github") "hidden" Jv.false';
      Fut.map (function Ok () -> Ok () | Error err -> warn "github:" (Jv.of_error err); Ok ())
        (Sync.guard (fun () ->
             let* link = Project.state ("github:" ^ Jstr.to_string id) in
             if Js.truthy link then begin
               let* () = App_github.start link in
               ignore (App_github.refresh ~remote:true ());
               ok ()
             end
             else ok ()))
    end
    else ok () in
  let* () =
    if hidden "lock" then begin
      if Folder.folder_supported () then Dom.set_prop (el "link-folder") "hidden" Jv.false'
      else begin
        (* Shown greyed, to say why it is not there (a click on a greyed
           button tells it too, for touch screens) *)
        let button = el "link-folder" in
        Dom.set_prop button "hidden" Jv.false';
        El.set_class (v "unavailable") true button;
        El.set_at (v "aria-disabled") (Some (v "true")) button;
        Dom.set_prop button "title" (Jv.of_string App_folder.unavailable)
      end;
      let dropbox_available () =
        let d = Config.get "DROPBOX" in Js.truthy (if Jv.is_none d then Jv.undefined else Jv.get d "appKey") in
      Dom.set_prop (el "link-dropbox") "hidden" (Jv.of_bool (not (dropbox_available ())));
      Fut.map (function Ok () -> Ok () | Error err -> warn "sync:" (Jv.of_error err); Ok ())
        (Sync.guard (fun () ->
             let* link = Project.folder id in
             if Js.truthy link
             && (if Jv.strict_equal (Jv.get link "kind") (Jv.of_string "dropbox") then dropbox_available ()
                 else Folder.folder_supported ())
             then App_folder.start_folder link
             else ok ()))
    end
    else ok () in
  let main = el "main" in
  on "main" "change" (fun _ ->
      let value = Dom.get_prop main "value" in
      ignore (Jv.call (project ()) "setMain" [| if Js.truthy value then value else Jv.null |]));
  (* Start again: the auxiliary files of the run are forgotten *)
  on "run" "click" (fun _ ->
      Jv.set App_compile.exports "needRestart" Jv.true';
      compile ());
  ok ()

let promise ok f = Fut.to_promise ~ok (Sync.guard f)

let exports =
  let o = Jv.obj [|
      "setStatus", Jv.callback ~arity:2 (fun state text -> set_status (Jv.to_string state) text; Jv.undefined);
      "notify", Jv.callback ~arity:2 (fun text is_error -> notify ~is_error:(Js.truthy is_error) (str text); Jv.undefined);
      "settings", Jv.callback ~arity:1 (fun _ ->
          let s = Lazy.force settings in
          El.set_class (v "swap") (Js.truthy (Jv.get s "swap")) (Document.body G.document);
          s);
      "saveSettings", Jv.callback ~arity:1 (fun _ -> save_settings (); Jv.undefined);
      "systemDark", Jv.callback ~arity:1 (fun _ -> Lazy.force system_dark);
      "isDark", Jv.callback ~arity:1 (fun _ -> Jv.of_bool (is_dark ()));
      "open", Jv.callback ~arity:1 (fun _ -> promise Fun.id open_project);
      "setupCrashes", Jv.callback ~arity:1 (fun _ -> setup_crashes (); Jv.undefined);
      "reportCrash", Jv.callback ~arity:3 (fun kind message stack ->
          let text x = if Jv.is_none x then Jstr.empty else str x in
          !report_crash (Jv.to_string kind) (text message) (text stack); Jv.undefined);
      "start", Jv.callback ~arity:1 (fun _ -> promise (fun () -> Jv.undefined) start);
      "links", Jv.callback ~arity:1 (fun _ -> promise (fun () -> Jv.undefined) links);
    |] in
  Js.property o "markState" ~get:(fun () -> Jv.of_string !mark_state) ~set:(fun _ -> Jv.undefined);
  Js.property o "firstVisit" ~get:(fun () -> Jv.of_bool !first_visit) ~set:(fun _ -> Jv.undefined);
  o
