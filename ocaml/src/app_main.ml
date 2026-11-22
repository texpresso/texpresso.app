(* (A port of what was left of the script of index.html: the order of its sections.) *)

let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok

(* An output for the tests (texpresso.outputs()) *)
let output (o : Output.t) : Console_api.output =
  { shown = (fun () -> Output.shown o); data = (fun () -> Output.data o); version = (fun () -> o.version) }

(* The preview for the tests (texpresso.preview) *)
let preview : Console_api.preview = {
  goto = (fun i -> Preview.goto (App.preview ()) i);
  point_at = (fun x y -> Preview.point_at (App.preview ()) x y);
  link_at = (fun x y ->
      Option.map (fun ({ action; _ } : Xdv.link) ->
          Option.map (function Xdv.Uri u -> Console_api.Uri u | Dest d -> Dest d) action)
        (Preview.link_at (App.preview ()) x y));
  count = (fun () -> Preview.count (App.preview ()));
  current = (fun () -> Preview.current (App.preview ()));
  last = (fun () -> Preview.last (App.preview ()));
  scale = (fun () -> Preview.scale (App.preview ()));
  mode = (fun () -> Preview.mode_js (Preview.mode (App.preview ())));
  set_mode = (fun m -> Preview.set_mode (App.preview ()) (Preview.mode_of m));
  glyphs = (fun i ->
      Option.map (fun (index, (l : Xdv.result)) ->
          index, Array.map (fun (g : Xdv.tagged) -> g.code, g.tx0, g.baseline) l.ptagged)
        (Option.bind !App.the_overlay (fun o -> Overlay.layout o i)));
}

(* window.texpresso: the app for the tests and the console *)
let console_api () : Console_api.t =
  let project = App.project () in {
  project = Project_js.to_js project;
  share = (fun () -> Project.share project);
  share_link = Collab.share_link;
  open_file = (fun path line column -> App.hooks.open_file path line column);
  compile = App_compile.compile;
  idle = App_compile.idle;
  get_text = App_editor_view.get_text;
  caret_state = App_tags.caret_state;
  set_text = App_editor_view.set_text;
  editor = App.editor (); preview;
  render_pages = App_compile.render_pages;
  run = (fun name ->
      Fut.map (function
          | Ok App_compile.Success b -> Ok (Console_api.Success b)
          | Ok (Fatal f) -> Ok (Console_api.Fatal f)
          | Error (f : App_compile.run_failure) -> Error (Js_error.v f.message))
        (App_compile.run name));
  add_files = (fun ~into entries -> Fut_result.guard (fun () -> App_files.add_files ~into entries));
  project_zip = App_files.project_zip;
  slides = (fun () -> !App_slides.slides);
  project_class = Project_js.class_js;
  open_project = App_projects.open_project;
  layout = (fun () -> { mode = !App_layout.mode; orient = !App_layout.orient; view = !App_layout.view });
  set_view = App_layout.set_view;
  set_keyboard = App_layout.set_keyboard;
  settings = Settings.live (App.settings ());
  shared = (fun () -> Option.map (fun sh ->
      { Console_api.peers = Collab.peers sh; users = Collab.users sh; kept = Collab.kept sh }) (App.shared ()));
  start_sharing = (fun () -> Fut_result.guard App_sharing.start_sharing);
  stop_sharing = (fun () -> Fut_result.guard App_sharing.stop_sharing);
  dvi = (fun () -> Output.data App.dvi);
  log = output App.log; terminal = output App.terminal; diag = output App.diag; dvi_output = output App.dvi;
  preview_at = App_index.preview_at;
  pages_showing = App_index.pages_showing;
  show_in_preview = App_tags.show_in_preview;
  ask_engine = App.hooks.ask_engine;
  go_to_definition = App_definitions.go_to_definition;
  go_back = App_definitions.go_back;
  outline = (fun () -> List.map App_outline.shown_json !App_outline.outline_shown);
  go_to_source = App_tags.go_to_source;
  problems = (fun () -> List.map (fun (i, (p : Diagnostics.problem)) ->
      { Console_api.i; severity = Diagnostics.severity_name p.severity; file = p.file; line = p.line;
        column = p.column; message = p.message; error = p.error; of_log = p.of_log }) !App.problems);
  worker = (fun () -> !App.worker);
  pause_engine = App.pause_engine;
  engine_paused = App.engine_paused;
  written = App.outputs; kept = (fun () -> Project.encode_kept (App.kept ()));
  (* whether a folder is synced; the GitHub repository linked *)
  folder_sync = (fun () -> Option.is_some !App.folder_sync);
  github = (fun () -> Option.map Github.where !App_github.github);
  seeds = App_outputs.output_seeds;
  export_pdf = (fun ~download ->
      Fut.map (Option.map (fun ({ pdf; log; left } : App_compile.export) -> { Console_api.pdf; log; left }))
        (App_compile.export_pdf ~download ()));
}

let main () : unit Fut.or_error =
  (* The engine needs JSPI, or a thread of its own (see worker.ml), in a
     page cross-origin isolated: made one by the service worker, the page
     reloaded (nothing started before) *)
  let engine = Engine_module.jspi () || Engine_module.threads_possible () in
  if not engine && Pwa.isolate_once "sw.js" then ok () else begin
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
  App_page_spelling.setup ();
  App_definitions.setup ();
  App_views.setup ();
  (* Changes made outside of the editor *)
  App_editor.watch_project ();
  App_files.setup ();
  App_projects.setup ();
  let* () = App_lock.setup () in
  App_settings.setup ();
  App_sharing.setup ();
  (* The chat of the panel, while the project is shared *)
  App_chat.setup ();
  App_outputs.setup ();
  App_outline.setup ();
  App_engine.setup ();
  App_layout.setup ();
  App_preview.setup ();
  App_slides.setup ();
  App_tags.setup ();
  (* (the side shown last: the outline needs the state above) *)
  if App_layout.side_is "outline" then App_outline.show_side (Jstr.v "outline");
  App_compile.setup ();
  if not engine then Dom_more.show_modal (App.el "engine-unsupported-dialog");
  Console_api.register (console_api ());
  (* The welcome of a first visit, the start, an installable app *)
  let* () = App_start.start () in
  (* A paper of arXiv in the address (#arxiv=ID) *)
  App_arxiv.setup ();
  (* The main menu *)
  App_menu.setup ();
  (* A folder on disk, Dropbox; a GitHub repository *)
  App_folder.setup ();
  App_github.setup ();
  App_zotero.setup ();
  (* The links of the project restored; the main file, the run button *)
  let* () = App_start.links () in
  ok ()
  end

(* The entry point of index.html: texpresso_ocaml.app.main () *)
let exports = Exports.async (fun () -> Fut_result.guard main)
