(* (A port of a section of the script of index.html.) *)

open Brr
open App

let shown id = not (El.prop El.Prop.hidden (el id))
let disabled id = El.prop (El.Prop.bool (v "disabled")) (el id)
let pressed id = match El.at (v "aria-pressed") (el id) with Some p -> Js.Str.equal p (v "true") | None -> false

let item ?action ?shortcut ?checked ?(radio = false) ?(disabled = false) ?(hidden = false) ?submenu label =
  Menubar.Item { label = v label; action; shortcut = Option.map v shortcut; checked; radio; disabled; hidden; submenu }
let item' ?action ?checked ?(radio = false) label =
  Menubar.Item { label; action; shortcut = None; checked; radio; disabled = false; hidden = false; submenu = None }

let flag = Option.value ~default:false
let ai_enabled () = match Settings.ai (settings ()) with Some ai -> flag ai.enabled | None -> false

(* When the passes run by themselves, and which pages are compiled (the
   menu ▾ next to ↻, and Document ▸ Passes and pages) *)
let passes_items () =
  let mode = Jstr.to_string (Settings.get (settings ()) Settings.passes)
  and low = Settings.get (settings ()) Settings.low_power in
  let passes value label =
    item label ~radio:true ~checked:(String.equal mode value) ~action:(fun () ->
        App_settings.set Settings.passes (v value);
        App_compile.send_passes_mode ()) in
  let pages low' label =
    item label ~radio:true ~checked:(Bool.equal low low') ~action:(fun () ->
        App_settings.set Settings.low_power low';
        App_compile.send_power ()) in
  [ item "Run the passes now" ~disabled:(App_compile.passes ()) ~action:(fun () -> App_compile.set_passes true);
    Menubar.Separator;
    Menubar.Heading (v "The passes run by themselves");
    passes "once" "When the project opens";
    passes "bibliography" "Then when the bibliography changes";
    passes "idle" "Whenever typing pauses";
    Menubar.Separator;
    Menubar.Heading (v "Pages compiled");
    pages true "Those on screen (low power)";
    pages false "On screen first, all when typing pauses" ]

(* The folder, Dropbox, GitHub: as the buttons of the bar of the files,
   those offered (File ▸ Synchronize, Synchronize ▾ of the projects) *)
let sync_items () =
  List.map (fun (id, label, action) -> item label ~action ~hidden:(not (shown id)) ~checked:(pressed id))
    [ "link-folder", "On disk…", App_folder.link_folder; "link-dropbox", "Dropbox…", App_folder.link_dropbox;
      "link-github", "GitHub…", (fun () -> ignore (App_github.link_clicked ())) ]

(* Ctrl+Alt+I (⌃⌘I on macOS, as VS Code's chat): from the editor (or
   anywhere) to the message of the panel's tab, opened if need be; from
   the panel back to the editor *)
let switch_shortcut () = if App_tags.platform = "mac" then "⌃⌘I" else "Ctrl+Alt+I"
let switch_focus () =
  let dialog = el "feedback-dialog" in
  match Document.active_el G.document with
  | Some f when Dom_more.contains dialog f -> Cm.View.focus (editor ())
  | _ ->
    Option.iter (fun (p : Panel.t) -> p.open_ None) !the_panel;
    Option.iter (fun t -> El.set_has_focus true t) (Dom.query dialog ".pane:not([hidden]) textarea")

let menus () =
  let platform = App_tags.platform and mod_ = App_tags.mod_ in
  let alt = if platform = "mac" then "⌥" else "Alt+" in
  let editor () = editor () in
  (* (the projects, this one's sharing and settings: in the dialog of the
     projects, as from the project's name) *)
  let file_menu () = [
    item "New" ~submenu:[ item "File…" ~action:App_files.new_file; item "Folder…" ~action:App_files.new_folder ];
    item "Upload" ~submenu:[ item "Files…" ~action:App_files.upload; item "Folder…" ~action:App_files.upload_folder ];
    Menubar.Separator;
    item "Export PDF" ~action:(fun () -> ignore (App_compile.export_pdf ())) ~disabled:(disabled "export-pdf");
    item "Download as .zip" ~action:(fun () -> ignore (App_files.download_project ()));
    Menubar.Separator;
    (* (as Synchronize ▾ of the projects says them) *)
    item "Synchronize" ~hidden:(not (List.exists shown [ "link-folder"; "link-dropbox"; "link-github" ]))
      ~submenu:(sync_items ());
    item "Bibliography from Zotero…" ~checked:(App_zotero.linked ()) ~action:(fun () -> ignore (App_zotero.link_clicked ()));
    item "Update the bibliography from Zotero" ~hidden:(not (App_zotero.linked ()))
      ~action:(fun () -> ignore (App_zotero.refresh ~force:true ()));
    Menubar.Separator;
    item "Projects…" ~action:App_projects.show;
    item "Open from arXiv…" ~action:App_arxiv.ask;
    item "Settings…" ~action:(fun () -> App_settings.show_settings None);
  ] in
  let edit_menu () =
    let off = not (App_tags.editable ()) in
    let read_only = off || Cm.read_only (Cm.View.state (editor ())) in
    let text = not off && not (Jstr.is_empty (App_tags.selected_text ())) in
    let run action () = Cm.View.focus (editor ()); App_tags.edit action () in
    let run_key key () = Cm.View.focus (editor ()); ignore (App_tags.run_key [ key ]) in
    [ item "Undo" ~shortcut:(mod_ ^ "Z") ~action:(run "undo") ~disabled:read_only;
      item "Redo" ~shortcut:(mod_ ^ if platform = "mac" then "⇧Z" else "Y") ~action:(run "redo") ~disabled:read_only;
      Menubar.Separator;
      item "Cut" ~shortcut:(mod_ ^ "X") ~action:(run "cut") ~disabled:(read_only || not text);
      item "Copy" ~shortcut:(mod_ ^ "C") ~action:(run "copy") ~disabled:(not text);
      item "Paste" ~shortcut:(mod_ ^ "V") ~action:(run "paste") ~disabled:read_only;
      item "Select all" ~shortcut:(mod_ ^ "A") ~action:(run "selectAll") ~disabled:off;
      Menubar.Separator;
      item "Find and replace" ~shortcut:(mod_ ^ "F") ~disabled:off ~action:(run_key "Mod-f");
      item "Go to line…" ~shortcut:(mod_ ^ alt ^ "G") ~disabled:off ~action:(run_key "Mod-Alt-g");
      item "Go to the definition" ~shortcut:"F12"
        ~disabled:(off || not (App_definitions.is_tex_file (open_path ())))
        ~action:(fun () -> Cm.View.focus (editor ()); ignore (App_definitions.go_to_definition None));
      item "Back from the definition" ~shortcut:(alt ^ ",")
        ~disabled:(not (App_definitions.can_go_back ()))
        ~action:(fun () -> Cm.View.focus (editor ()); ignore (App_definitions.go_back ()));
      Menubar.Separator;
      item "Show the line in the preview" ~shortcut:(alt ^ "Enter") ~disabled:off ~hidden:(App_tags.show_cursor ())
        ~action:(fun () -> ignore (App_tags.show_in_preview ())) ]
    @ (if ai_enabled () then
         [ Menubar.Separator;
           item "Explain the selection with AI" ~disabled:(not text) ~action:(fun () -> ask_ai (v "Explain the selected text."));
           item "Ask AI…" ~action:(fun () -> open_panel "ai") ]
       else []) in
  let view_menu () =
    let wide = !App_layout.mode = "wide" in
    let panes p = String.equal (App_layout.panes ()) p in
    let cursor () = Settings.get (settings ()) Settings.cursor in
    let swap () = Settings.get (settings ()) Settings.swap and dark_pages () = Settings.get (settings ()) Settings.dark_pages in
    let theme = Settings.get (settings ()) Settings.theme in
    let set_zoom z () =
      Preview.set_zoom (preview ()) (zoom_mode (Zoom_name (v z)));
      Project.set_meta (project ()) [ Zoom (Zoom_name (v z)) ] in
    [ item "Files" ~checked:(if wide then not (App_layout.files_hidden ())
                             else El.class' (v "drawer") (Document.body G.document))
        ~action:(fun () -> App_layout.toggle_files ());
      (* (one of them: as Edit · Both · Window · PDF at the top) *)
      item "Panes" ~hidden:(not wide && !App_layout.mode = "single") ~submenu:[
        item "Editor only" ~radio:true ~checked:(panes "edit" && not !preview_detached) ~hidden:(not wide)
          ~action:(fun () -> App_layout.set_panes "edit");
        item "Editor and preview" ~radio:true ~checked:(panes "both" && not !preview_detached) ~hidden:(not wide)
          ~action:(fun () -> App_layout.set_panes "both");
        item "Preview in a window" ~radio:true ~checked:!preview_detached ~hidden:(!App_layout.mode = "single")
          ~action:(fun () -> if wide then App_layout.set_panes "window" else App_layout.set_view "window");
        item "Preview only" ~radio:true ~checked:(panes "pdf" && not !preview_detached) ~hidden:(not wide)
          ~action:(fun () -> App_layout.set_panes "pdf") ];
      item "Preview on the left" ~checked:(swap ()) ~action:(fun () -> App_settings.set Settings.swap (not (swap ())));
      item "Problems and output" ~checked:(not (El.class' (v "collapsed") (el "bottom"))) ~action:App_engine.toggle_bottom;
      item "AI assistance" ~hidden:(not (ai_enabled ())) ~action:(fun () -> open_panel "ai");
      item "Editor ⇄ message" ~shortcut:(switch_shortcut ()) ~action:switch_focus;
      Menubar.Separator;
      (* the preview *)
      item "Zoom" ~submenu:[ item "Zoom in" ~action:(fun () -> Preview.zoom_step (preview ()) 1.);
                             item "Zoom out" ~action:(fun () -> Preview.zoom_step (preview ()) (-1.));
                             item "Fit width" ~action:(set_zoom "fit-width");
                             item "Fit page" ~action:(set_zoom "fit-page") ];
      item "Slides (one at a time)" ~checked:!App_slides.slides ~action:App_slides.toggle;
      item "The cursor in the preview" ~checked:(cursor ()) ~action:(fun () -> App_settings.set Settings.cursor (not (cursor ())));
      Menubar.Separator;
      item "Theme" ~submenu:(List.map (fun (value, label) ->
          item label ~radio:true ~checked:(Js.Str.equal theme (v value)) ~action:(fun () -> App_settings.set Settings.theme (v value)))
          [ "auto", "Auto (as the system)"; "light", "Light"; "dark", "Dark" ]);
      item "Theme applies to the preview" ~checked:(dark_pages ())
        ~action:(fun () -> App_settings.set Settings.dark_pages (not (dark_pages ()))) ] in
  let document_menu () =
    let main = el "main" in
    let options = Dom.query_all main "option" in
    let bundle = (bundle ()) in
    let bundles = Config.bundles () in
    [ item "Main file" ~disabled:(List.is_empty options) ~submenu:(List.map (fun o ->
          let value () = El.prop El.Prop.value o in
          item' (El.prop (El.Prop.jstr (v "textContent")) o) ~radio:true
            ~checked:(Js.Str.equal (value ()) (El.prop El.Prop.value main))
            ~action:(fun () ->
                let path = value () in
                Project.set_main (project ()) (if Jstr.is_empty path then None else Some path)))
          options);
      item "Engine" ~submenu:(App_engine.items ());
      item "TeX Live" ~submenu:(List.map (fun (b : Engine_messages.bundle) ->
          let same = String.equal b.name bundle.name in
          item' (v b.title) ~radio:true ~checked:same
            ~action:(fun () -> if not same then ignore (App_settings.change_bundle (v b.name)))) bundles);
      Menubar.Separator;
      item "Passes and pages" ~submenu:(passes_items ());
      item "Rebuild from scratch" ~action:App_compile.rebuild ~disabled:(disabled "run") ] in
  [ { Menubar.label = v "File"; title = None; items = file_menu };
    { label = v "Edit"; title = None; items = edit_menu };
    { label = v "View"; title = None; items = view_menu };
    { label = v "Document"; title = None; items = document_menu } ]

let setup () =
  ignore (Menubar.create ~f10:false (el "passes-menu")
            [ { label = v "▾"; title = Some (v "When the passes run by themselves, and which pages are compiled");
                items = passes_items } ]);
  (* + in the bar of the files: what adds files *)
  ignore (Menubar.create ~f10:false (el "add-menu")
            [ { label = v "+"; title = Some (v "Add: a new file or folder, or files from this device");
                items = (fun () -> [ item "New file…" ~action:App_files.new_file;
                                     item "New folder…" ~action:App_files.new_folder;
                                     item "Upload files…" ~action:App_files.upload;
                                     item "Upload a folder…" ~action:App_files.upload_folder;
                                     Menubar.Separator;
                                     item "Bibliography from Zotero…" ~checked:(App_zotero.linked ())
                                       ~action:(fun () -> ignore (App_zotero.link_clicked ())) ]) } ]);
  (* The dialog of the projects: Synchronize ▾ next to Share…, New project ▾
     above the list (each closes the dialog first) *)
  let from_dialog = App_projects.from_dialog in
  let dialog_item (label, action) = match label with
    | "" -> Menubar.Separator
    | label -> item label ~action:(from_dialog action) in
  ignore (Menubar.create ~f10:false (el "project-sync-menu")
            [ { label = v "Synchronize ▾"; title = Some (v "Keep the files of this project in sync with a folder on disk, Dropbox or GitHub");
                items = (fun () ->
                    List.map (function
                        | Menubar.Item ({ action = Some f; _ } as i) -> Menubar.Item { i with action = Some (from_dialog f) }
                        | i -> i) (sync_items ())) } ]);
  ignore (Menubar.create ~f10:false (el "projects-new-menu")
            [ { label = v "New project ▾"; title = Some (v "A new project: empty, from a paper of arXiv, or one shared with you");
                items = (fun () -> List.map dialog_item
                            [ "Empty project…", (fun () -> El.click (el "new-project"));
                              "From arXiv…", App_arxiv.ask;
                              "", ignore;
                              "Join a shared project…", App_projects.ask_join ]) } ]);
  ignore (Ev.listen ~opts:(Ev.listen_opts ~capture:true ()) Ev.keydown (fun e ->
      let k = Ev.as_type e in
      (* (by the key, not its place: AltGr+I, a letter on some layouts, is Ctrl+Alt too) *)
      let mac = App_tags.platform = "mac" in
      if Js.Str.equal (Jstr.lowercased (Ev.Keyboard.key k)) (v "i") && Ev.Keyboard.ctrl_key k && not (Ev.Keyboard.shift_key k)
         && (if mac then Ev.Keyboard.meta_key k && not (Ev.Keyboard.alt_key k)
             else Ev.Keyboard.alt_key k && not (Ev.Keyboard.meta_key k)) then begin
        Ev.prevent_default e;
        switch_focus ()
      end) (Document.as_target G.document));
  (* (the manual: the ? at the right, with the version) *)
  if Config.has_version () then
    El.set_prop El.Prop.title (Jstr.concat [ v "Manual (TeXpresso "; Config.version (); v ")" ]) (el "help");
  let compact () = !App_layout.mode <> "wide" in
  let bar = Menubar.create ~compact (el "menubar") (menus ()) in
  let menu_compact = ref (compact ()) in
  ignore (Ev.listen Ev.resize (fun _ ->
      if compact () <> !menu_compact then begin menu_compact := compact (); Menubar.render bar end)
      (Window.as_target G.window));
  (* Installed: the projects are kept even when the device is short of space *)
  if Window.matches_media G.window (v "(display-mode: standalone)") then Dom_views.persist_storage ()
