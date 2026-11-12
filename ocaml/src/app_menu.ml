(* (A port of a section of the script of index.html.) *)

open Brr
open App

let click id () = El.click (el id)
let shown id = not (Js.truthy (Dom.get_prop (el id) "hidden"))
let pressed id = match El.at (v "aria-pressed") (el id) with Some p -> Js.Str.equal p (v "true") | None -> false

let item ?action ?shortcut ?checked ?(disabled = false) ?(hidden = false) ?submenu label =
  Menubar.Item { label = v label; action; shortcut = Option.map v shortcut; checked; disabled; hidden; submenu }
let item' ?action ?checked label = Menubar.Item { label; action; shortcut = None; checked; disabled = false; hidden = false; submenu = None }

let flag x = Js.truthy x
let s k = Jv.get (settings ()) k
let ai_enabled () = flag (Jv.get (s "ai") "enabled")
let change_setting name value = App_settings.change_setting (Jv.of_string name) value

let menus () =
  let platform = App_tags.platform and mod_ = App_tags.mod_ in
  let alt = if platform = "mac" then "⌥" else "Alt+" in
  let editor () = editor () in
  let project_menu () = [
    item "Open a project…" ~action:App_projects.show;
    item "New project…" ~action:(click "new-project");
    item "Duplicate…" ~action:(fun () -> ignore (App_projects.duplicate (App_projects.current_project ())));
    item "Rename…" ~action:(click "rename-project");
    item "Delete…" ~action:(click "delete-project");
    Menubar.Separator;
    item "Share…" ~action:(click "share");
    item "Join a shared project…" ~action:App_projects.ask_join;
    Menubar.Separator;
    item "New file…" ~action:(click "new-file");
    item "Upload files…" ~action:(click "upload");
    item "Upload a folder…" ~action:(click "upload-folder");
    item "Export PDF" ~action:(click "export-pdf") ~disabled:(flag (Dom.get_prop (el "export-pdf") "disabled"));
    item "Download as .zip" ~action:(click "download");
    Menubar.Separator;
    item "Sync with a folder…" ~action:(click "link-folder") ~hidden:(not (shown "link-folder")) ~checked:(pressed "link-folder");
    item "Sync with Dropbox…" ~action:(click "link-dropbox") ~hidden:(not (shown "link-dropbox")) ~checked:(pressed "link-dropbox");
    item "GitHub…" ~action:(click "link-github") ~hidden:(not (shown "link-github")) ~checked:(pressed "link-github");
    Menubar.Separator;
    item "Settings…" ~action:(click "settings");
  ] in
  let edit_menu () =
    let off = not (App_tags.editable ()) in
    let read_only = off || flag (Jv.get (Jv.get (editor ()) "state") "readOnly") in
    let text = not off && not (Jstr.is_empty (App_tags.selected_text ())) in
    let run action () = ignore (Jv.call (editor ()) "focus" [||]); App_tags.edit action () in
    let run_key key () = ignore (Jv.call (editor ()) "focus" [||]); ignore (App_tags.run_key [ key ]) in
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
        ~disabled:(off || not (App_definitions.is_tex_file (Js.nullable Jv.of_jstr (open_path ()))))
        ~action:(fun () -> ignore (Jv.call (editor ()) "focus" [||]); ignore (App_definitions.go_to_definition None));
      item "Back from the definition" ~shortcut:(alt ^ ",")
        ~disabled:(Jv.to_int (Jv.get App_definitions.definition_stack "length") = 0)
        ~action:(fun () -> ignore (Jv.call (editor ()) "focus" [||]); ignore (App_definitions.go_back ()));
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
    let layout = App_layout.l () in
    let panes p = Jv.strict_equal (Jv.get layout "panes") (Jv.of_string p) in
    let cursor () = let c = s "cursor" in if Jv.is_none c then true else flag c in
    let theme = let t = s "theme" in if Jv.is_none t then Jv.of_string "auto" else t in
    let set_zoom z () =
      Preview.set_zoom (preview ()) (Preview.mode_of (Jv.of_string z));
      Project.set_meta (project ()) (Untyped.value (Jv.obj [| "zoom", Jv.of_string z |])) in
    [ item "Files" ~checked:(if wide then not (flag (Jv.get layout "filesHidden"))
                             else El.class' (v "drawer") (Document.body G.document))
        ~action:(fun () -> App_layout.toggle_files ());
      item "Editor only" ~checked:(panes "edit" && not !preview_detached) ~hidden:(not wide) ~action:(fun () -> App_layout.set_panes "edit");
      item "Editor and preview" ~checked:(panes "both" && not !preview_detached) ~hidden:(not wide) ~action:(fun () -> App_layout.set_panes "both");
      item "Preview in a window" ~checked:!preview_detached ~hidden:(!App_layout.mode = "single")
        ~action:(fun () -> if wide then App_layout.set_panes "window" else App_layout.set_view "window");
      item "Preview only" ~checked:(panes "pdf" && not !preview_detached) ~hidden:(not wide) ~action:(fun () -> App_layout.set_panes "pdf");
      item "Preview on the left" ~checked:(flag (s "swap")) ~action:(fun () -> change_setting "swap" (Jv.of_bool (not (flag (s "swap")))));
      item "Problems and output" ~checked:(not (El.class' (v "collapsed") (el "bottom"))) ~action:(click "toggle-bottom");
      item "AI assistance" ~hidden:(not (ai_enabled ())) ~action:(fun () -> open_panel "ai");
      Menubar.Separator;
      item "Zoom in" ~action:(click "zoom-in");
      item "Zoom out" ~action:(click "zoom-out");
      item "Fit width" ~action:(set_zoom "fit-width");
      item "Fit page" ~action:(set_zoom "fit-page");
      item "Slides (one at a time)" ~checked:(pressed "slides") ~action:(click "slides");
      Menubar.Separator;
      item "The cursor in the preview" ~checked:(cursor ()) ~action:(fun () -> change_setting "cursor" (Jv.of_bool (not (cursor ()))));
      item "Theme" ~submenu:(List.map (fun (value, label) ->
          item label ~checked:(Jv.strict_equal theme (Jv.of_string value)) ~action:(fun () -> change_setting "theme" (Jv.of_string value)))
          [ "auto", "Auto (as the system)"; "light", "Light"; "dark", "Dark" ]);
      item "Theme applies to the preview" ~checked:(flag (s "darkPages"))
        ~action:(fun () -> change_setting "darkPages" (Jv.of_bool (not (flag (s "darkPages"))))) ] in
  let document_menu () =
    let main = el "main" in
    let options = Jv.to_list El.of_jv (Jv.call (Jv.get Jv.global "Array") "from" [| Dom.get_prop main "options" |]) in
    let bundle = (bundle ()) in
    let bundles = Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.call (Config.get "BUNDLES") "values" [||] |]) in
    [ item "Main file" ~disabled:(List.is_empty options) ~submenu:(List.map (fun o ->
          item' (Jv.to_jstr (Dom.get_prop o "textContent"))
            ~checked:(Jv.strict_equal (Dom.get_prop o "value") (Dom.get_prop main "value"))
            ~action:(fun () ->
                Dom.set_prop main "value" (Dom.get_prop o "value");
                ignore (Jv.call (El.to_jv main) "dispatchEvent"
                          [| Jv.new' (Jv.get Jv.global "Event") [| Jv.of_string "change"; Jv.obj [| "bubbles", Jv.true' |] |] |])))
          options);
      item "Engine" ~submenu:(App_engine.items ());
      item "TeX Live" ~submenu:(List.map (fun b ->
          let same = Jv.strict_equal (Jv.get b "name") (Jv.get bundle "name") in
          item' (str (Jv.get b "title")) ~checked:same
            ~action:(fun () -> if not same then ignore (App_settings.change_bundle (Jv.get b "name")))) bundles);
      Menubar.Separator;
      item "Rebuild from scratch" ~action:(click "run") ~disabled:(flag (Dom.get_prop (el "run") "disabled")) ] in
  [ { Menubar.label = v "Project"; title = None; items = project_menu };
    { label = v "Edit"; title = None; items = edit_menu };
    { label = v "View"; title = None; items = view_menu };
    { label = v "Document"; title = None; items = document_menu } ]

let setup () =
  (* (the manual: the ? at the right, with the version) *)
  let version = Config.get "VERSION" in
  if Js.truthy version then Dom.set_prop (el "help") "title" (Jv.of_jstr (Jstr.concat [ v "Manual (TeXpresso "; str version; v ")" ]));
  let compact () = !App_layout.mode <> "wide" in
  let bar = Menubar.create ~compact (el "menubar") (menus ()) in
  let menu_compact = ref (compact ()) in
  ignore (Ev.listen Ev.resize (fun _ ->
      if compact () <> !menu_compact then begin menu_compact := compact (); Menubar.render bar end)
      (Window.as_target G.window));
  (* Installed: the projects are kept even when the device is short of space *)
  if Jv.to_bool (Jv.get (Jv.call Jv.global "matchMedia" [| Jv.of_string "(display-mode: standalone)" |]) "matches") then begin
    let storage = Jv.get (Jv.get Jv.global "navigator") "storage" in
    if not (Jv.is_none storage) && not (Jv.is_none (Jv.get storage "persist")) then ignore (Jv.call storage "persist" [||])
  end
