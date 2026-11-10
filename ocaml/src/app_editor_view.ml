(* Editor: one state per text file, keeping undo history and selection;
   the view, its extensions (keys, completion, hints, the review of the
   changes of AI assistance); the files of a shared project edited in
   their Y.Text.

   (A port of a section of the script of index.html.) *)

open App

let new_ name args = Jv.new' (Jv.get Jv.global name) args
let cm = Cm.get

let states = lazy (new_ "Map" [||]) (* path → EditorState *)
let open_path = ref Jv.null
(* The edits shown before the engine has them (overlay.ml), and the
   version of the texts sent to the worker (the output says which it is
   made of) *)
let overlay = ref Jv.null
let text_version = ref 0
(* The edits sent, by version: the places of the clock read before them
   move with them (edits.ml, tags.ml) *)
let sent_edits = lazy (Jv.new' (Jv.get Edits.exports "Edits") [||])
let edited = lazy (new_ "Set" [||]) (* paths edited, not yet saved in the project *)

let compartment () = Jv.new' (cm "Compartment") [||]
let editor_theme = lazy (compartment ()) (* see setTheme *)
let editor_keys = lazy (compartment ())  (* see setKeys *)
let editor_spell = lazy (compartment ()) (* see spellFor *)

let is_tex_open () = App_definitions.is_tex_file !open_path
let tex_completion = lazy (Jv.of_list Fun.id [ Jv.obj [| "autocomplete", Jv.callback ~arity:1 (fun context ->
    if is_tex_open () then Jv.apply (Lazy.force App_definitions.tex_complete) [| context |] else Jv.null) |] ])

let key k run = Jv.obj [| "key", Jv.of_string k; "run", Jv.callback ~arity:1 (fun _ -> Jv.of_bool (run ())) |]
let keymap keys = Jv.call (cm "keymap") "of" [| Jv.of_list Fun.id keys |]

let common = lazy (
  let review = !App_assistance.review in
  [ Jv.call (Lazy.force editor_theme) "of" [| Jv.of_list Fun.id [] |];
    Jv.get review "extension";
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
    Jv.call Hints.exports "hoverHints" [| Jv.callback ~arity:2 (fun view target ->
        if is_tex_open () then App_definitions.hint_at (Jv.get view "state") target else Jv.null); Jv.undefined |];
    Jv.call (cm "StreamLanguage") "define" [| cm "stex" |];
    Jv.get (cm "EditorView") "lineWrapping";
    Jv.call (Jv.get (cm "EditorView") "updateListener") "of" [| Jv.callback ~arity:1 (fun update ->
        let changes = Jv.get update "changes" in
        if Js.truthy (Jv.get update "docChanged") then begin
          let before = Jv.get (Jv.get update "startState") "doc" in
          if Js.truthy !open_path && not (Jv.is_none !overlay) then
            ignore (Jv.call !overlay "edited" [| !open_path; changes; before; Jv.get (Jv.get update "state") "doc" |]);
          App_editor.on_edit changes;
          (* (after on_edit: the outline waits from this edit) *)
          if Js.truthy !open_path then App_outline.edited (Jv.to_jstr !open_path) changes before
        end
        else if Js.truthy (Jv.get update "selectionSet") then
          App_editor.on_cursor (List.exists (fun t -> Jv.to_bool (Jv.call t "isUserEvent" [| Jv.of_string "select.preview" |]))
                                  (Jv.to_list Fun.id (Jv.get update "transactions")));
        Jv.undefined) |] ])
let extensions = lazy (Jv.of_list Fun.id (cm "basicSetup" :: Lazy.force common))
let create_state doc extensions =
  Jv.call (cm "EditorState") "create" [| Jv.obj [| "doc", doc; "extensions", extensions |] |]
let editor = lazy (Jv.new' (cm "EditorView")
                     [| Jv.obj [| "parent", Brr.El.to_jv (el "source");
                                  "state", Jv.call (cm "EditorState") "create" [| Jv.obj [| "extensions", Lazy.force extensions |] |] |] |])

(* The files of a shared project are edited in their Y.Text, with an
   undo history of the edits made here (collab.ml) *)
let state_texts = lazy (new_ "Map" [||]) (* path → the Y.Text of its state *)
let state_of path =
  let states = Lazy.force states and state_texts = Lazy.force state_texts in
  let state = Jv.call states "get" [| path |] in
  let shared = shared () in
  let ytext = if Jv.is_none shared then Jv.null else Jv.call shared "text" [| path |] in
  let ytext = if Jv.is_none ytext then Jv.null else ytext in
  let known = Jv.call state_texts "get" [| path |] in
  let known = if Jv.is_none known then Jv.null else known in
  let state = if Js.truthy state && not (Jv.strict_equal known ytext) then Jv.null else state in
  if Js.truthy state then state
  else begin
    let state =
      if Js.truthy ytext then
        create_state (Jv.call ytext "toString" [||]) (Jv.of_list Fun.id (
            cm "collabSetup"
            :: Jv.apply (cm "yCollab") [| ytext; Jv.get shared "awareness";
                                         Jv.obj [| "undoManager", Jv.call shared "undoManager" [| path |] |] |]
            :: Jv.call Authors.exports "authorship" [| ytext; shared; Jv.callback ~arity:1 (fun _ ->
                Jv.of_bool !App_sharing.show_authors) |]
            :: Lazy.force common))
      else
        create_state (Jv.call Project.exports "decodeText" [| Jv.call (files ()) "get" [| path |] |])
          (Lazy.force extensions) in
    ignore (Jv.call states "set" [| path; state |]);
    ignore (Jv.call state_texts "set" [| path; ytext |]);
    state
  end

(* The text of an edited file that the worker has, so that changes can be
   sent as patches: path → { doc, ascii, changes } (see app_editor.ml) *)
let sent_texts = lazy (new_ "Map" [||])

let editor_state path =
  if Jv.strict_equal path !open_path then Jv.get (Lazy.force editor) "state"
  else Jv.call (Lazy.force states) "get" [| path |]

let doc () = Jv.get (Jv.get (Lazy.force editor) "state") "doc"
let get_text () = Jv.call (doc ()) "toString" [||]
let set_text text =
  ignore (Jv.call (Lazy.force editor) "dispatch"
            [| Jv.obj [| "changes", Jv.obj [| "from", Jv.of_int 0; "to", Jv.get (doc ()) "length"; "insert", text |] |] |])

let exports =
  let o = Jv.obj [|
      "setup", Jv.callback ~arity:1 (fun _ ->
          Jv.obj [| "states", Lazy.force states; "sentEdits", Lazy.force sent_edits; "edited", Lazy.force edited;
                    "editorTheme", Lazy.force editor_theme; "editorKeys", Lazy.force editor_keys;
                    "editorSpell", Lazy.force editor_spell; "editor", Lazy.force editor;
                    "stateTexts", Lazy.force state_texts; "sentTexts", Lazy.force sent_texts |]);
      "stateOf", Jv.callback ~arity:1 state_of;
      "editorState", Jv.callback ~arity:1 editor_state;
      "getText", Jv.callback ~arity:1 (fun _ -> get_text ());
      "setText", Jv.callback ~arity:1 (fun text -> set_text text; Jv.undefined);
    |] in
  Js.property o "openPath" ~get:(fun () -> !open_path) ~set:(fun x -> open_path := x; Jv.undefined);
  Js.property o "overlay" ~get:(fun () -> !overlay) ~set:(fun x -> overlay := x; Jv.undefined);
  Js.property o "textVersion" ~get:(fun () -> Jv.of_int !text_version)
    ~set:(fun x -> text_version := Jv.to_int x; Jv.undefined);
  o
