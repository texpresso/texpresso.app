(* (A port of a section of the script of index.html.) *)

open Brr
open App

let click id () = El.click (el id)
let shown id = not (El.prop El.Prop.hidden (el id))
let disabled id = El.prop (El.Prop.bool (v "disabled")) (el id)
let pressed id = match El.at (v "aria-pressed") (el id) with Some p -> Js.Str.equal p (v "true") | None -> false

let item ?action ?shortcut ?checked ?(radio = false) ?(disabled = false) ?(hidden = false) ?submenu label =
  Menubar.Item { label = v label; action; shortcut = Option.map v shortcut; checked; radio; disabled; hidden; submenu }
let item' ?action ?checked ?(radio = false) label =
  Menubar.Item { label; action; shortcut = None; checked; radio; disabled = false; hidden = false; submenu = None }

let flag = Option.value ~default:false
let ai_enabled () = match Settings.ai (settings ()) with Some ai -> flag ai.enabled | None -> false
let change_setting = App_settings.change_setting
let change_bool name b = change_setting name (App_settings.Checked b)

let menus () =
  let platform = App_tags.platform and mod_ = App_tags.mod_ in
  let alt = if platform = "mac" then "⌥" else "Alt+" in
  let editor () = editor () in
  (* (the projects, this one's sharing and settings: in the dialog of the
     projects, as from the project's name) *)
  let file_menu () = [
    item "New file…" ~action:(click "new-file");
    item "New folder…" ~action:App_files.new_folder;
    item "Upload files…" ~action:(click "upload");
    item "Upload a folder…" ~action:(click "upload-folder");
    item "Export PDF" ~action:(click "export-pdf") ~disabled:(disabled "export-pdf");
    item "Download as .zip" ~action:(click "download");
    Menubar.Separator;
    (* (as This project says them: Synced with) *)
    item "Sync with" ~hidden:(not (List.exists shown [ "link-folder"; "link-dropbox"; "link-github" ]))
      ~submenu:(List.map (fun (id, label) -> item label ~action:(click id) ~hidden:(not (shown id)) ~checked:(pressed id))
                  [ "link-folder", "A folder…"; "link-dropbox", "Dropbox…"; "link-github", "GitHub…" ]);
    Menubar.Separator;
    item "Projects…" ~action:App_projects.show;
    item "Settings…" ~action:(click "settings");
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
      item "Preview on the left" ~checked:(swap ()) ~action:(fun () -> change_bool "swap" (not (swap ())));
      item "Problems and output" ~checked:(not (El.class' (v "collapsed") (el "bottom"))) ~action:(click "toggle-bottom");
      item "AI assistance" ~hidden:(not (ai_enabled ())) ~action:(fun () -> open_panel "ai");
      Menubar.Separator;
      (* the preview *)
      item "Zoom" ~submenu:[ item "Zoom in" ~action:(click "zoom-in");
                             item "Zoom out" ~action:(click "zoom-out");
                             item "Fit width" ~action:(set_zoom "fit-width");
                             item "Fit page" ~action:(set_zoom "fit-page") ];
      item "Slides (one at a time)" ~checked:(pressed "slides") ~action:(click "slides");
      item "The cursor in the preview" ~checked:(cursor ()) ~action:(fun () -> change_bool "cursor" (not (cursor ())));
      Menubar.Separator;
      item "Theme" ~submenu:(List.map (fun (value, label) ->
          item label ~radio:true ~checked:(Js.Str.equal theme (v value)) ~action:(fun () -> change_setting "theme" (App_settings.Value (v value))))
          [ "auto", "Auto (as the system)"; "light", "Light"; "dark", "Dark" ]);
      item "Theme applies to the preview" ~checked:(dark_pages ())
        ~action:(fun () -> change_bool "darkPages" (not (dark_pages ()))) ] in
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
                El.set_prop El.Prop.value (value ()) main;
                ignore (Ev.dispatch (Ev.create ~init:(Ev.init ~bubbles:true ()) Ev.change) (El.as_target main))))
          options);
      item "Engine" ~submenu:(App_engine.items ());
      item "TeX Live" ~submenu:(List.map (fun (b : Engine_messages.bundle) ->
          let same = String.equal b.name bundle.name in
          item' (v b.title) ~radio:true ~checked:same
            ~action:(fun () -> if not same then ignore (App_settings.change_bundle (v b.name)))) bundles);
      Menubar.Separator;
      item "Rebuild from scratch" ~action:(click "run") ~disabled:(disabled "run") ] in
  [ { Menubar.label = v "File"; title = None; items = file_menu };
    { label = v "Edit"; title = None; items = edit_menu };
    { label = v "View"; title = None; items = view_menu };
    { label = v "Document"; title = None; items = document_menu } ]

let setup () =
  (* + in the bar of the files: what adds files *)
  ignore (Menubar.create ~f10:false (el "add-menu")
            [ { label = v "+"; title = Some (v "Add: a new file or folder, or files from this device");
                items = (fun () -> [ item "New file…" ~action:(click "new-file");
                                     item "New folder…" ~action:App_files.new_folder;
                                     item "Upload files…" ~action:(click "upload");
                                     item "Upload a folder…" ~action:(click "upload-folder") ]) } ]);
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
