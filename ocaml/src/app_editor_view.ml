(* (A port of a section of the script of index.html.) *)

open App

let is_tex_open () = App_definitions.is_tex_file (open_path ())

let key k run = Cm.Keymap.binding k (fun _ -> run ())

let common = lazy (
  let review = Option.get !App_assistance.review in
  [ Cm.Compartment.of_ (Lazy.force editor_theme) (Cm.Extension.list []);
    Review.extension review;
    (* (before the keys of vim, which move by pages too) *)
    Cm.Extension.highest (Cm.Keymap.of_ [ key "PageDown" (fun () -> App_slides.slide_page 1);
                                          key "PageUp" (fun () -> App_slides.slide_page (-1)) ]);
    Cm.Compartment.of_ (Lazy.force editor_keys) (Cm.Extension.list []);
    Cm.Compartment.of_ (Lazy.force editor_spell) (Cm.Extension.list []);
    Cm.Setup.keymap ~exports:[ "indentWithTab" ]
      [ key "Alt-Enter" (fun () -> ignore (App_tags.show_in_preview ()); true);
        key "F12" (fun () -> ignore (App_definitions.go_to_definition None); true);
        key "Alt-." (fun () -> ignore (App_definitions.go_to_definition None); true);
        key "Alt-," App_definitions.go_back ];
    (* the completions of the engine, in TeX files (one source: the
       completion goes on while it is the same) *)
    Cm.Completion.language_data (fun context ->
        if is_tex_open () then Some (Lazy.force App_definitions.tex_complete context) else None);
    (* what a command does, the mouse staying on it *)
    Hints.hover_hints (fun view target ->
        if not (is_tex_open ()) then Fut.return None
        else Fut.map (function Ok h -> h | Error _ -> None) (App_definitions.hint_at (Cm.View.state view) (Some target)));
    Cm.Setup.stex ();
    Cm.Extension.export "lineWrapping";
    Cm.Update.listener (fun update ->
        let changes = Cm.Update.changes update in
        if Cm.Update.doc_changed update then begin
          let before = Cm.State.doc (Cm.Update.start_state update) in
          (match !the_overlay, open_path () with
           | Some o, Some path -> Overlay.edited o path changes before (Cm.State.doc (Cm.Update.state update))
           | _ -> ());
          App_editor.on_edit changes;
          (* (after on_edit: the outline waits from this edit) *)
          Option.iter (fun path -> App_outline.edited path changes before) (open_path ())
        end
        else if Cm.Update.selection_set update then
          App_editor.on_cursor (List.exists (fun t -> Cm.Transaction.is_user_event t "select.preview")
                                  (Cm.Update.transactions update))) ])
let extensions = lazy (Cm.Extension.list (Cm.Extension.export "basicSetup" :: Lazy.force common))
let make_editor () =
  Cm.View.create ~parent:(el "source") (Cm.State.create ~doc:Jstr.empty (Lazy.force extensions))

(* The files of a shared project are edited in their Y.Text, with an
   undo history of the edits made here (collab.ml) *)
let state_of path =
  let state = Js_map.find_opt states path in
  let shared = shared () in
  let ytext = match shared with Some sh -> Collab.text sh path | None -> None in
  let same = match Js_map.find_opt state_texts path, ytext with
    | Some known, Some ytext -> known == ytext
    | None, None -> true
    | _ -> false in
  match state with
  | Some state when same -> state
  | _ ->
    let state =
      match shared, ytext with
      | Some sh, Some ytext ->
        Cm.State.create ~doc:(Yjs.Text.to_jstr ytext) (Cm.Extension.list (
            Cm.Extension.export "collabSetup"
            :: Cm.Setup.y_collab ytext (Collab.awareness sh) ~undo_manager:(Collab.undo_manager sh path)
            :: Authors.authorship ytext sh (fun () -> !App_sharing.show_authors)
            :: Lazy.force common))
      | _ ->
        let state = Cm.State.create ~doc:(Project.decode_text (Option.get (file path))) (Lazy.force extensions) in
        (* (the text of the project: that sent whole, unless patches were
           sent since) *)
        (match !the_overlay, App_editor.project_text_version path with
         | Some o, Some version -> Overlay.opened o path (Cm.State.doc state) version
         | _ -> ());
        state in
    Js_map.replace states path state;
    (* (none: as null) *)
    (match ytext with Some ytext -> Js_map.replace state_texts path ytext | None -> ignore (Js_map.remove state_texts path));
    state

let doc () = Cm.State.doc (Cm.View.state (editor ()))
let get_text () = Cm.Text.to_string (doc ())
let set_text text =
  Cm.View.dispatch ~changes:[ { from = 0; to_ = Some (Cm.Text.length (doc ())); insert = text } ] (editor ())

let setup () =
  the_editor := Some (make_editor ())

let () = hooks.state_of <- state_of
