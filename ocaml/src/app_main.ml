(* The main thread of the page: the sections of the app (app_*.ml) set up
   in order, and the console API (window.texpresso). The state they share
   is in app.ml.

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

(* An output for the tests (window.texpresso.outputs) *)
let output_js (o : Output.t) =
  let js = Jv.obj [| "shown", Jv.callback ~arity:1 (fun _ -> Brr.Tarray.to_jv (Output.shown o)) |] in
  Js.getter js "data" (fun () -> Brr.Tarray.to_jv (Output.data o));
  Js.getter js "version" (fun () -> Jv.of_int o.version);
  js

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

(* window.texpresso: the app for the tests and the console *)
let console_api () =
  let project = Project.to_js (App.project ()) in
  let thunk f = Jv.callback ~arity:1 (fun _ -> f ()) in
  let unit_promise f = Fut.to_promise ~ok:(fun () -> Jv.undefined) (Sync.guard f) in
  Jv.obj [|
    "project", project;
    "openFile", Jv.callback ~arity:3 (fun path line column ->
        let opt x = if Jv.is_none x then None else Some (Jv.to_int x) in
        App.hooks.open_file (if Jv.is_none path then None else Some (Jv.to_jstr path)) (opt line) (opt column);
        Jv.undefined);
    "compile", thunk (fun () -> Fut.to_promise ~ok:(fun () -> Jv.undefined) (Fut.map Result.ok (App_compile.compile ())));
    "idle", thunk App_compile.idle;
    "getText", thunk App_editor_view.get_text;
    "setText", Jv.callback ~arity:1 (fun text -> App_editor_view.set_text text; Jv.undefined);
    "editor", App.editor (); "preview", preview_js ();
    "renderPages", thunk App_compile.render_pages; "run", Jv.callback ~arity:1 App_compile.run;
    "setFile", Jv.callback ~arity:2 (fun path contents -> Jv.call project "put" [| path; contents |]);
    "removeFile", Jv.callback ~arity:1 (fun path -> Jv.call project "remove" [| path |]);
    "addFiles", Jv.callback ~arity:2 (fun entries o ->
        let into = if Jv.is_none o then Jstr.empty else let i = Jv.get o "into" in if Jv.is_none i then Jstr.empty else Jv.to_jstr i in
        unit_promise (fun () ->
            App_files.add_files ~into (Jv.to_list (fun e -> Jv.to_jstr (Jv.Jarray.get e 0), Jv.Jarray.get e 1) entries)));
    "projectZip", thunk (fun () -> Fut.to_promise ~ok:Brr.Blob.to_jv (App_files.project_zip ()));
    "slides", thunk (fun () -> Jv.of_bool !App_slides.slides);
    "Project", Project.class_js;
    "openProject", Jv.callback ~arity:1 (fun id -> App_projects.open_project (Jv.to_jstr id); Jv.undefined);
    "layout", thunk (fun () ->
        Jv.obj [| "mode", Jv.of_string !App_layout.mode; "orient", Jv.of_string !App_layout.orient;
                  "view", Js.nullable Jv.of_string !App_layout.view |]);
    "setView", Jv.callback ~arity:1 (fun x -> App_layout.set_view (Jv.to_string x); Jv.undefined);
    "setKeyboard", Jv.callback ~arity:1 (fun h -> App_layout.set_keyboard (Jv.to_float h); Jv.undefined);
    "settings", App.settings ();
    "shared", thunk (fun () -> match App.shared () with
      | Some sh -> Jv.obj [| "peers", Jv.of_int (Collab.peers sh); "users", Jv.of_list Fun.id (Collab.users sh);
                             "kept", Collab.kept sh |]
      | None -> Jv.null);
    "startSharing", thunk (fun () -> unit_promise App_sharing.start_sharing);
    "stopSharing", thunk (fun () -> unit_promise App_sharing.stop_sharing);
    "shareLink", thunk (fun () ->
        let share = Jv.get project "share" in
        if Js.truthy share then Jv.of_jstr (Collab.share_link share) else share);
    "dvi", thunk (fun () -> Brr.Tarray.to_jv (Output.data App.dvi));
    "outputs", thunk (fun () -> Jv.obj [| "log", output_js App.log; "terminal", output_js App.terminal;
                                        "diag", output_js App.diag |]);
    "previewAt", Jv.callback ~arity:2 (fun path line ->
        Js.nullable Jv.of_int (if Js.truthy path then App_index.preview_at (Jv.to_jstr path) (Jv.to_int line) else None));
    "pagesShowing", Jv.callback ~arity:3 (fun path l0 l1 ->
        Jv.of_list Jv.of_int (if Js.truthy path then App_index.pages_showing (Jv.to_jstr path) (Jv.to_int l0) (Jv.to_int l1) else []));
    "showInPreview", thunk (fun () -> Jv.of_bool (App_tags.show_in_preview ()));
    "askEngine", Jv.callback ~arity:1 (fun q -> Fut.to_promise ~ok:Fun.id (Fut.map Result.ok (App_definitions.ask q)));
    "goToDefinition", Jv.callback ~arity:1 (fun pos ->
        Fut.to_promise ~ok:(fun () -> Jv.undefined)
          (Fut.map Result.ok (App_definitions.go_to_definition (if Jv.is_none pos then None else Some (Jv.to_int pos)))));
    "goBack", thunk (fun () -> Jv.of_bool (App_definitions.go_back ()));
    "outline", thunk (fun () -> Jv.of_list App_outline.shown_js !App_outline.outline_shown);
    "goToSource", Jv.callback ~arity:1 (fun p ->
        App_tags.go_to_source (Jv.to_int (Jv.get p "index"), Jv.to_float (Jv.get p "x"), Jv.to_float (Jv.get p "y"));
        Jv.undefined);
    "problems", thunk (fun () -> Jv.of_list App_problems.problem_js !App.problems);
    "worker", thunk (fun () -> !App.worker);
    "written", thunk App.outputs; "kept", thunk App.kept;
    (* whether a folder is synced; the GitHub repository linked *)
    "folderSync", thunk (fun () -> if !App.folder_sync <> None then Jv.obj [||] else Jv.null);
    "github", thunk (fun () -> match !App_github.github with
      | Some repo -> Jv.obj [| "where", Jv.of_jstr (Github.where repo) |]
      | None -> Jv.null);
    "seeds", thunk App_outputs.output_seeds;
    "exportPdf", Jv.callback ~arity:1 (fun o ->
        let download = Jv.is_none o || (let d = Jv.get o "download" in Jv.is_undefined d || Js.truthy d) in
        Fut.to_promise ~ok:Fun.id (Fut.map Result.ok (App_compile.export_pdf ~download ())));
  |]

let main () : unit Fut.or_error =
  (* The state of the document, the notices, the settings of this
     browser, the project opened, its bundle and engine: app_start.ml *)
  App_start.apply_settings ();
  let* () = App_start.open_project () in
  (* The panel in a corner: feedback, AI assistance *)
  App_assistance.setup ();
  (* Crash reports, unless turned off in the settings *)
  App_start.setup_crashes ();
  (* Editor: one state per text file, the view *)
  App_editor_view.setup ();
  App_editor.setup ();
  App_spelling.setup ();
  App_definitions.setup ();
  App_views.setup ();
  (* Changes made outside of the editor *)
  App_editor.watch_project ();
  App_files.setup ();
  App_projects.setup ();
  let* () = App_lock.setup () in
  App_settings.setup ();
  App_sharing.setup ();
  App_outputs.setup ();
  App_outline.setup ();
  App_engine.setup ();
  let layout = App_layout.setup () in
  App_preview.setup ();
  App_slides.setup ();
  App_tags.setup ();
  (* (the side shown last: the outline needs the state above) *)
  if Jv.strict_equal (Jv.get layout "side") (Jv.of_string "outline") then App_outline.show_side (Jstr.v "outline");
  App_compile.setup ();
  Jv.set Jv.global "texpresso" (console_api ());
  (* The welcome of a first visit, the start, an installable app *)
  let* () = App_start.start () in
  (* The main menu *)
  App_menu.setup ();
  (* A folder on disk, Dropbox; a GitHub repository *)
  App_folder.setup ();
  App_github.setup ();
  (* The links of the project restored; the main file, the run button *)
  let* () = App_start.links () in
  ok ()

(* The entry point of index.html: texpresso_ocaml.app.main () *)
let exports = Jv.callback ~arity:1 (fun _ ->
    Fut.to_promise ~ok:(fun () -> Jv.undefined) (Sync.guard main))
