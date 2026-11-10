(* Editor: one state per text file, keeping undo history and selection;
   the view, its extensions (keys, completion, hints, the review of the
   changes of AI assistance); the files of a shared project edited in
   their Y.Text.

   (A port of a section of the script of index.html.) *)

open App

let new_ name args = Jv.new' (Jv.get Jv.global name) args
let cm = Cm.get

let is_tex_open () = App_definitions.is_tex_file (Js.nullable Jv.of_jstr (open_path ()))
let tex_completion = lazy (Jv.of_list Fun.id [ Jv.obj [| "autocomplete", Jv.callback ~arity:1 (fun context ->
    if is_tex_open () then Jv.apply (Lazy.force App_definitions.tex_complete) [| context |] else Jv.null) |] ])

let key k run = Jv.obj [| "key", Jv.of_string k; "run", Jv.callback ~arity:1 (fun _ -> Jv.of_bool (run ())) |]
let keymap keys = Jv.call (cm "keymap") "of" [| Jv.of_list Fun.id keys |]

let common = lazy (
  let review = Option.get !App_assistance.review in
  [ Jv.call (Lazy.force editor_theme) "of" [| Jv.of_list Fun.id [] |];
    review.extension;
    (* (before the keys of vim, which move by pages too) *)
    Jv.call (cm "Prec") "highest" [| keymap [ key "PageDown" (fun () -> App_slides.slide_page 1);
                                              key "PageUp" (fun () -> App_slides.slide_page (-1)) ] |];
    Jv.call (Lazy.force editor_keys) "of" [| Jv.of_list Fun.id [] |];
    Jv.call (Lazy.force editor_spell) "of" [| Jv.of_list Fun.id [] |];
    keymap [ cm "indentWithTab";
             key "Alt-Enter" (fun () -> ignore (App_tags.show_in_preview ()); true);
             key "F12" (fun () -> ignore (App_definitions.go_to_definition None); true);
             key "Alt-." (fun () -> ignore (App_definitions.go_to_definition None); true);
             key "Alt-," App_definitions.go_back ];
    (* the completions of the engine, in TeX files (one source: the
       completion goes on while it is the same) *)
    Jv.call (Jv.get (cm "EditorState") "languageData") "of"
      [| Jv.callback ~arity:3 (fun _ _ _ -> Lazy.force tex_completion) |];
    (* what a command does, the mouse staying on it *)
    Hints.hover_hints (fun view target ->
        if not (is_tex_open ()) then Fut.return None
        else Fut.map (function Ok h -> h | Error _ -> None) (App_definitions.hint_at (Jv.get view "state") (Some target)));
    Jv.call (cm "StreamLanguage") "define" [| cm "stex" |];
    Jv.get (cm "EditorView") "lineWrapping";
    Jv.call (Jv.get (cm "EditorView") "updateListener") "of" [| Jv.callback ~arity:1 (fun update ->
        let changes = Jv.get update "changes" in
        if Js.truthy (Jv.get update "docChanged") then begin
          let before = Jv.get (Jv.get update "startState") "doc" in
          (match !the_overlay, open_path () with
           | Some o, Some path -> Overlay.edited o path changes before (Jv.get (Jv.get update "state") "doc")
           | _ -> ());
          App_editor.on_edit changes;
          (* (after on_edit: the outline waits from this edit) *)
          Option.iter (fun path -> App_outline.edited path changes before) (open_path ())
        end
        else if Js.truthy (Jv.get update "selectionSet") then
          App_editor.on_cursor (List.exists (fun t -> Jv.to_bool (Jv.call t "isUserEvent" [| Jv.of_string "select.preview" |]))
                                  (Jv.to_list Fun.id (Jv.get update "transactions")));
        Jv.undefined) |] ])
let extensions = lazy (Jv.of_list Fun.id (cm "basicSetup" :: Lazy.force common))
let create_state doc extensions =
  Jv.call (cm "EditorState") "create" [| Jv.obj [| "doc", doc; "extensions", extensions |] |]
let make_editor () =
  Jv.new' (cm "EditorView")
    [| Jv.obj [| "parent", Brr.El.to_jv (el "source");
                 "state", Jv.call (cm "EditorState") "create" [| Jv.obj [| "extensions", Lazy.force extensions |] |] |] |]

(* The files of a shared project are edited in their Y.Text, with an
   undo history of the edits made here (collab.ml) *)
let state_of path =
  let state = Jv.call states "get" [| Jv.of_jstr path |] in
  let shared = shared () in
  let ytext = match shared with Some sh -> Collab.text sh path | None -> Jv.null in
  let known = Jv.call state_texts "get" [| Jv.of_jstr path |] in
  let known = if Jv.is_none known then Jv.null else known in
  let state = if Js.truthy state && not (Jv.strict_equal known ytext) then Jv.null else state in
  if Js.truthy state then state
  else begin
    let state =
      match shared with
      | Some sh when Js.truthy ytext ->
        create_state (Jv.call ytext "toString" [||]) (Jv.of_list Fun.id (
            cm "collabSetup"
            :: Jv.apply (cm "yCollab") [| ytext; sh.sawareness;
                                         Jv.obj [| "undoManager", Collab.undo_manager sh path |] |]
            :: Authors.authorship ytext sh (fun () -> !App_sharing.show_authors)
            :: Lazy.force common))
      | _ ->
        create_state (Jv.of_jstr (Project.decode_text (Option.get (file path))))
          (Lazy.force extensions) in
    ignore (Jv.call states "set" [| Jv.of_jstr path; state |]);
    ignore (Jv.call state_texts "set" [| Jv.of_jstr path; ytext |]);
    state
  end

let doc () = Jv.get (Jv.get (editor ()) "state") "doc"
let get_text () = Jv.call (doc ()) "toString" [||]
let set_text text =
  ignore (Jv.call (editor ()) "dispatch"
            [| Jv.obj [| "changes", Jv.obj [| "from", Jv.of_int 0; "to", Jv.get (doc ()) "length"; "insert", text |] |] |])

let setup () =
  the_editor := Some (make_editor ());
  state_of_ref := state_of

let exports =
  Jv.obj [|
    "getText", Jv.callback ~arity:1 (fun _ -> get_text ());
    "setText", Jv.callback ~arity:1 (fun text -> set_text text; Jv.undefined);
  |]
