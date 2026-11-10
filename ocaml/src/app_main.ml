(* The main thread of the page: the sections of the app (app_*.ml) set up
   in order, and the state they share, read through App.get (app.ml).

   Main thread – creates a module worker and talks to it. The project
   files live here (and in IndexedDB, see project.ml); they are shared
   with the worker, which resolves lookups in user files first, then in
   the bundle.

   Live preview: edits trigger a compilation, and pages are rendered as
   soon as the engine outputs them. With the JSPI backend, compilation is
   incremental: a single run lasts the whole session, changed files are
   sent to the engine, which rolls back to a snapshot before the first
   change. Otherwise each change starts a new run (at most one running,
   plus one pending with the latest files).

   (A port of what was left of the script of index.html: the order of its
   sections, its variables.) *)

let ( let* ) = Sync.( let* )
let ok = Sync.ok

let setup m = ignore (Jv.call m "setup" [||])
let await_js p = Sync.await_js p

(* The functions of the sections the others call, by their names in
   index.html: name, section *)
let functions = [
  "changeEngine", App_settings.exports; "changeSetting", App_settings.exports; "changeBundle", App_settings.exports;
  "notify", App_start.exports; "setStatus", App_start.exports; "reportCrash", App_start.exports;
  "isDark", App_start.exports; "saveSettings", App_start.exports;
  "reveal", App_layout.exports; "saveLayout", App_layout.exports;
  "askAi", App_assistance.exports; "enableAi", App_assistance.exports;
  "askEngine", App_definitions.exports; "showBundleFile", App_definitions.exports;
  "packageLoaded", App_definitions.exports; "isTexFile", App_definitions.exports;
  "goToDefinition", App_definitions.exports; "goBack", App_definitions.exports;
  "showInPreview", App_tags.exports; "showCursor", App_tags.exports; "markCursor", App_tags.exports; "editable", App_tags.exports;
  "selectedText", App_tags.exports; "runKey", App_tags.exports;
  "saveEdits", App_editor.exports; "flushEdits", App_editor.exports; "sendCursor", App_editor.exports;
  "sentWhole", App_editor.exports; "sendPatches", App_editor.exports;
  "compile", App_compile.exports; "outputComplete", App_compile.exports; "sendPower", App_compile.exports;
  "sendView", App_compile.exports; "drawnPage", App_compile.exports;
  "renderFiles", App_files.exports;
  "updateOutline", App_outline.exports;
  "stateOf", App_editor_view.exports; "editorState", App_editor_view.exports;
  "spellMode", App_spelling.exports; "dictionaryList", App_spelling.exports; "setSpell", App_spelling.exports;
]

(* The variables of the sections the others read (and set): name,
   section *)
let variables = [
  "fatalMessage", App_compile.exports; "needRestart", App_compile.exports; "lastEdit", App_compile.exports;
  "busy", App_compile.exports; "debounce", App_compile.exports; "dirty", App_compile.exports;
  "worker", App_compile.exports; "waitingDraw", App_compile.exports;
  "openPath", App_editor_view.exports; "textVersion", App_editor_view.exports;
  "markState", App_start.exports; "firstVisit", App_start.exports;
  "changesUntaken", App_tags.exports;
]

(* The channels of the output of the engine (enum output_channel in
   engine/src/rmain.c; 2, SyncTeX in the former driver, is not read: the
   tags replace it) *)
let chan_dvi = 0 and chan_log = 1 and chan_out = 3 and chan_diag = 4
let chan_clock = 5 and chan_files = 6 and chan_calls = 7
let newline = 10 and record_end = 0 (* records of the diagnostics, see diagnostics.ml *)

(* The preview for the tests (window.texpresso.preview) *)
let preview_js () =
  let o = Jv.obj [|
      "goto", Jv.callback ~arity:1 (fun i -> Preview.goto (App.preview ()) (Jv.to_int i); Jv.undefined);
      "pointAt", Jv.callback ~arity:2 (fun x y ->
          match Preview.point_at (App.preview ()) (Jv.to_float x) (Jv.to_float y) with
          | Some (index, x, y) -> Jv.obj [| "index", Jv.of_int index; "x", Jv.of_float x; "y", Jv.of_float y |]
          | None -> Jv.null);
      "linkAt", Jv.callback ~arity:2 (fun x y ->
          match Preview.link_at (App.preview ()) (Jv.to_float x) (Jv.to_float y) with
          | Some { action; _ } ->
            Jv.obj [| "action", (match action with
                | Some (Uri u) -> Jv.obj [| "uri", Jv.of_jstr u |]
                | Some (Dest d) -> Jv.obj [| "dest", Jv.of_jstr d |]
                | None -> Jv.null) |]
          | None -> Jv.null);
    |] in
  Js.getter o "count" (fun () -> Jv.of_int (Preview.count (App.preview ())));
  Js.getter o "current" (fun () -> Jv.of_int (App.preview ()).current);
  Js.getter o "last" (fun () -> Jv.of_float (App.preview ()).last);
  Js.property o "mode" ~get:(fun () -> Preview.mode_js (App.preview ()).mode)
    ~set:(fun m -> (App.preview ()).mode <- Preview.mode_of m; Jv.undefined);
  Js.getter o "scale" (fun () -> Jv.of_float (App.preview ()).scale);
  o

(* loaders: { loadDropbox, loadGitHub }, the code of Dropbox and GitHub
   loaded on demand (import() of index.html) *)
let main loaders : unit Fut.or_error =
  let env = Jv.obj [||] in
  App.js := env;
  let set k x = Jv.set env k x in
  let get k = Jv.get env k in
  List.iter (fun (k, m) -> set k (Jv.get m k)) functions;
  List.iter (fun (k, m) ->
      Js.property env k ~get:(fun () -> Jv.get m k) ~set:(fun x -> Jv.set m k x; Jv.undefined)) variables;
  (* (open_file path: no line, no column) *)
  set "openFile" (Jv.callback ~arity:3 (fun path line column ->
      let null x = if Jv.is_undefined x then Jv.null else x in
      Jv.call App_views.exports "openFile" [| path; null line; null column |]));
  set "loadDropbox" (Jv.get loaders "loadDropbox");
  set "loadGitHub" (Jv.get loaders "loadGitHub");
  set "decoder" (Jv.new' (Jv.get Jv.global "TextDecoder") [||]);
  (* The state of the document, the notices, the settings of this
     browser, the project opened, its bundle and engine: app_start.ml *)
  set "settings" (Jv.call App_start.exports "settings" [||]);
  set "systemDark" (Jv.call App_start.exports "systemDark" [||]);
  let* opened = await_js (Jv.call App_start.exports "open" [||]) in
  List.iter (fun k -> set k (Jv.get opened k)) [ "project"; "kept"; "bundle"; "engines"; "engine" ];
  (* Files written by TeX: those of the current run (path → contents) *)
  set "outputs" (Jv.new' (Jv.get Jv.global "Map") [||]);
  (* the Shared of the project while it is shared and this tab edits it *)
  set "shared" Jv.null;
  (* The panel in a corner: feedback, AI assistance: app_assistance.ml *)
  setup App_assistance.exports;
  ignore (Jv.call App_assistance.exports "review" [||]);
  set "panel" (Jv.call App_assistance.exports "panel" [||]);
  set "assist" (Jv.call App_assistance.exports "assist" [||]);
  (* Crash reports, unless turned off in the settings *)
  ignore (Jv.call App_start.exports "setupCrashes" [||]);
  (* Editor: one state per text file, the view: app_editor_view.ml *)
  let view = Jv.call App_editor_view.exports "setup" [||] in
  List.iter (fun k -> set k (Jv.get view k))
    [ "states"; "sentEdits"; "edited"; "editorTheme"; "editorKeys"; "editorSpell"; "editor"; "stateTexts"; "sentTexts" ];
  setup App_editor.exports;
  setup App_spelling.exports;
  set "definitionStack" (Jv.get App_definitions.exports "definitionStack");
  setup App_definitions.exports;
  setup App_views.exports;
  set "pendingPut" (Jv.new' (Jv.get Jv.global "Set") [||]);
  set "pendingRemove" (Jv.new' (Jv.get Jv.global "Set") [||]);
  (* Changes made outside of the editor *)
  ignore (Jv.call App_editor.exports "watchProject" [||]);
  setup App_files.exports;
  setup App_projects.exports;
  (* the folder on disk the project is synced with, if any *)
  set "folderSync" Jv.null;
  let* _ = await_js (Jv.call App_lock.exports "setup" [||]) in
  (* The colors of the pages of the preview (set once the preview is made) *)
  set "pageColors" (Jv.callback ~arity:1 (fun _ -> Jv.undefined));
  setup App_settings.exports;
  setup App_sharing.exports;
  setup App_outputs.exports;
  (* Outputs of the current run, assembled from offset-tagged chunks *)
  let output ?sep () = Jv.new' (Jv.get App_runs.exports "Output")
      (match sep with Some s -> [| Jv.of_int s |] | None -> [||]) in
  let dvi = output () and log = output ~sep:newline () and terminal = output ~sep:newline ()
  and diag = output ~sep:record_end () in
  let clock_out = output () and files_out = output () and calls_out = output () in
  List.iter (fun (k, x) -> set k x)
    [ "dvi", dvi; "log", log; "terminal", terminal; "diag", diag;
      "clockOut", clock_out; "filesOut", files_out; "callsOut", calls_out ];
  let channels = Jv.obj [||] in
  List.iter (fun (c, x) -> Jv.set channels (string_of_int c) x)
    [ chan_dvi, dvi; chan_log, log; chan_out, terminal; chan_diag, diag;
      chan_clock, clock_out; chan_files, files_out; chan_calls, calls_out ];
  set "channels" channels;
  setup App_outline.exports;
  setup App_engine.exports;
  set "layout" (Jv.call App_layout.exports "setup" [||]);
  let preview = Jv.call App_preview.exports "setup" [||] in
  List.iter (fun k -> set k (Jv.get preview k)) [ "slideWindow"; "bundleFiles"; "downloads" ];
  setup App_slides.exports;
  setup App_tags.exports;
  List.iter (fun k -> set k (Jv.get App_tags.exports k)) [ "platform"; "mod"; "editing" ];
  set "textVersionOf" (Jv.get App_compile.exports "textVersionOf");
  (* (the side shown last: the outline needs the state above) *)
  if Jv.strict_equal (Jv.get (get "layout") "side") (Jv.of_string "outline") then
    ignore (Jv.call App_outline.exports "showSide" [| Jv.of_string "outline" |]);
  setup App_compile.exports;
  (* Exposed for testing from the console *)
  let project = get "project" in
  let fn m k = Jv.get m k in
  let thunk f = Jv.callback ~arity:1 (fun _ -> f ()) in
  Jv.set Jv.global "texpresso" (Jv.obj [|
      "project", project; "openFile", get "openFile"; "compile", get "compile";
      "idle", fn App_compile.exports "idle"; "getText", fn App_editor_view.exports "getText";
      "setText", fn App_editor_view.exports "setText"; "editor", get "editor"; "preview", preview_js ();
      "renderPages", fn App_compile.exports "renderPages"; "run", fn App_compile.exports "run";
      "setFile", Jv.callback ~arity:2 (fun path contents -> Jv.call project "put" [| path; contents |]);
      "removeFile", Jv.callback ~arity:1 (fun path -> Jv.call project "remove" [| path |]);
      "addFiles", fn App_files.exports "addFiles"; "projectZip", fn App_files.exports "projectZip";
      "slides", thunk (fun () -> Jv.get App_slides.exports "on");
      "Project", Jv.get Project.exports "Project"; "openProject", fn App_projects.exports "openProject";
      "layout", thunk (fun () -> Jv.obj [| "mode", Jv.call App_layout.exports "mode" [||];
                                          "orient", Jv.call App_layout.exports "orient" [||];
                                          "view", Jv.call App_layout.exports "view" [||] |]);
      "setView", fn App_layout.exports "setView"; "setKeyboard", fn App_layout.exports "setKeyboard";
      "settings", get "settings";
      "shared", thunk (fun () -> get "shared");
      "startSharing", fn App_sharing.exports "startSharing"; "stopSharing", fn App_sharing.exports "stopSharing";
      "shareLink", thunk (fun () ->
          let share = Jv.get project "share" in
          if Js.truthy share then Jv.call Collab.exports "shareLink" [| share |] else share);
      "dvi", thunk (fun () -> Jv.get dvi "data");
      "outputs", thunk (fun () -> Jv.obj [| "log", log; "terminal", terminal; "diag", diag |]);
      "previewAt", Jv.callback ~arity:2 (fun path line ->
          Js.nullable Jv.of_int (if Js.truthy path then App_index.preview_at (Jv.to_jstr path) (Jv.to_int line) else None));
      "pagesShowing", Jv.callback ~arity:3 (fun path l0 l1 ->
          Jv.of_list Jv.of_int (if Js.truthy path then App_index.pages_showing (Jv.to_jstr path) (Jv.to_int l0) (Jv.to_int l1) else []));
      "showInPreview", get "showInPreview";
      "askEngine", get "askEngine"; "goToDefinition", get "goToDefinition"; "goBack", get "goBack";
      "outline", thunk (fun () -> Jv.call App_outline.exports "shown" [||]);
      "goToSource", Jv.callback ~arity:1 (fun p ->
          App_tags.go_to_source (Jv.to_int (Jv.get p "index"), Jv.to_float (Jv.get p "x"), Jv.to_float (Jv.get p "y"));
          Jv.undefined);
      "problems", thunk (fun () -> Jv.call App_problems.exports "list" [||]);
      "worker", thunk (fun () -> get "worker");
      "folderSync", thunk (fun () -> get "folderSync");
      "github", thunk (fun () -> Jv.call App_github.exports "repo" [||]);
      "written", thunk (fun () -> get "outputs"); "kept", thunk (fun () -> get "kept");
      "seeds", thunk (fun () -> Jv.call App_outputs.exports "outputSeeds" [||]);
      "exportPdf", fn App_compile.exports "exportPdf";
    |]);
  (* The welcome of a first visit, the start, an installable app *)
  let* _ = await_js (Jv.call App_start.exports "start" [||]) in
  (* The main menu *)
  setup App_menu.exports;
  (* A folder on disk, Dropbox; a GitHub repository *)
  ignore (Jv.call App_folder.exports "hooks" [||]);
  setup App_folder.exports;
  setup App_github.exports;
  (* The links of the project restored; the main file, the run button *)
  let* _ = await_js (Jv.call App_start.exports "links" [||]) in
  ok ()

let exports = Jv.callback ~arity:1 (fun loaders ->
    Fut.to_promise ~ok:(fun () -> Jv.undefined) (Sync.guard (fun () -> main loaders)))
