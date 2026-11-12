(* (A port of sections of the script of index.html.) *)

open Brr
open App
open App_jv


open App_index

(* Lines from 1, columns in code points *)
let high c = c >= 0xD800 && c <= 0xDBFF
let low c = c >= 0xDC00 && c <= 0xDFFF
let code_points s =
  let n = Jstr.length s in
  let rec count i acc = if i >= n then acc
    else if low (Js.Str.code_at s i) && i > 0 && high (Js.Str.code_at s (i - 1)) then count (i + 1) acc
    else count (i + 1) (acc + 1) in
  count 0 0
let place_of doc pos =
  let line = Jv.call doc "lineAt" [| Jv.of_int pos |] in
  let from = Jv.to_int (Jv.get line "from") in
  Jv.to_int (Jv.get line "number"), code_points (Jstr.slice ~stop:(pos - from) (Jv.to_jstr (Jv.get line "text")))
let pos_of doc line column =
  let lines = Jv.to_int (Jv.get doc "lines") in
  let l = Jv.call doc "line" [| Jv.of_int (Int.max 1 (Int.min line lines)) |] in
  let text = Jv.to_jstr (Jv.get l "text") in
  let n = Jstr.length text in
  let rec go i column =
    if i >= n || column <= 0 then i
    else go (if high (Js.Str.code_at text i) && i + 1 < n && low (Js.Str.code_at text (i + 1)) then i + 2 else i + 1) (column - 1) in
  Jv.to_int (Jv.get l "from") + go 0 column
let editor_doc () = Jv.get (Jv.get (editor ()) "state") "doc"

let project_file name = App_engine.project_file name

(* The characters of a kind (word, space, other) around the one at pos,
   which the editor's double-click selects *)
let surrogate = Js.re {|[\uDC00-\uDFFF]|}
let group_at state pos =
  let line = Jv.call (Jv.get state "doc") "lineAt" [| Jv.of_int pos |] in
  let text = Jv.get line "text" and from0 = Jv.to_int (Jv.get line "from") in
  let kind = Jv.call state "charCategorizer" [| Jv.of_int pos |] in
  let len = Jv.to_int (Jv.get text "length") in
  if len = 0 then pos, pos
  else begin
    let char_at i = Jv.call (Jv.get Jv.global "String") "fromCodePoint" [| Jv.call text "codePointAt" [| Jv.of_int i |] |] in
    let unit_at i = Jv.to_jstr (Jv.call text "charAt" [| Jv.of_int i |]) in
    let kind_of i = Jv.apply kind [| char_at i |] in
    let i = Int.min (pos - from0) (len - 1) in
    let i = if i > 0 && Js.test surrogate (unit_at i) then i - 1 else i in
    let k = kind_of i in
    let from = ref i and to_ = ref (i + Jv.to_int (Jv.get (char_at i) "length")) in
    let stop = ref false in
    while not !stop && !from > 0 do
      let j = !from - 1 in
      let j = if j > 0 && Js.test surrogate (unit_at j) then j - 1 else j in
      if not (Jv.strict_equal (kind_of j) k) then stop := true else from := j
    done;
    while !to_ < len && Jv.strict_equal (kind_of !to_) k do to_ := !to_ + Jv.to_int (Jv.get (char_at !to_) "length") done;
    from0 + !from, from0 + !to_
  end

(* Editing from the preview, forwarded to the editor: the keys of copy,
   cut, paste, undo, redo and select all when the preview has the focus,
   and a menu on a right click. Undo, redo and select all run what the
   editor binds to their keys: its history, or that of Yjs for a shared
   file (which undoes only the local changes). *)
let platform =
  let p = Jv.to_jstr (Jv.get (Jv.get Jv.global "navigator") "platform") in
  if Js.test (Js.re "Mac|iPhone|iPad") p then "mac" else if Js.test (Js.re "Win") p then "win" else "linux"
let editable () = Option.is_some (open_path ()) && not (Js.truthy (Dom.get_prop (el "source") "hidden"))
let run_key names =
  editable () &&
  let ed = editor () in
  List.exists (fun bindings ->
      List.exists (fun b ->
          let k = Jv.get b platform in
          let k = if Js.truthy k then k else Jv.get b "key" in
          List.exists (fun n -> Jv.strict_equal k (Jv.of_string n)) names
          && (let run = Jv.get b "run" in not (Jv.is_none run) && Js.truthy (Jv.apply run [| ed |])))
        (Jv.to_list Fun.id bindings))
    (Jv.to_list Fun.id (Jv.call (Jv.get ed "state") "facet" [| Cm_jv.get "keymap" |]))
let selected_text () =
  let state = Jv.get (editor ()) "state" in
  let ranges = Jv.to_list Fun.id (Jv.get (Jv.get state "selection") "ranges") in
  Jstr.concat ~sep:(Jv.to_jstr (Jv.get state "lineBreak"))
    (List.filter_map (fun r -> if Js.truthy (Jv.get r "empty") then None
                       else Some (Jv.to_jstr (Jv.call state "sliceDoc" [| Jv.get r "from"; Jv.get r "to" |]))) ranges)
let replace_selection text user_event =
  let ed = editor () in
  let state = Jv.get ed "state" in
  if editable () && not (Js.truthy (Jv.get state "readOnly")) then
    ignore (Jv.call ed "dispatch" [| Jv.call state "replaceSelection" [| Jv.of_jstr text |];
                                     Jv.obj [| "userEvent", Jv.of_string user_event; "scrollIntoView", Jv.true' |] |])
let notify_error text = notify ~is_error:true ((v text))
let clipboard () = Jv.get (Jv.get Jv.global "navigator") "clipboard"
let write_clipboard text : bool Fut.t =
  Fut.map (function
      | Ok _ -> true
      | Error _ -> notify_error "The browser refused to copy: use the keyboard (Ctrl+C) instead"; false)
    (Sync.guard (fun () -> Js_error.await (Jv.call (clipboard ()) "writeText" [| Jv.of_jstr text |])))
let editing = [
  "cut", (fun () -> let t = selected_text () in
           if not (Jstr.is_empty t) then
             ignore (Fut.map (fun ok -> if ok then replace_selection Jstr.empty "delete.cut") (write_clipboard t)));
  "copy", (fun () -> let t = selected_text () in if not (Jstr.is_empty t) then ignore (write_clipboard t));
  "paste", (fun () ->
      ignore (Fut.map (function
          | Ok text -> replace_selection (Jv.to_jstr text) "input.paste"
          | Error _ -> notify_error "The browser refused to paste: use the keyboard (Ctrl+V) instead")
          (Sync.guard (fun () -> Js_error.await (Jv.call (clipboard ()) "readText" [||])))));
  "undo", (fun () -> ignore (run_key [ "Mod-z" ]));
  "redo", (fun () -> ignore (run_key [ "Mod-y"; "Mod-Shift-z"; "Ctrl-Shift-z" ]));
  "selectAll", (fun () -> ignore (run_key [ "Mod-a" ])) ]
let edit name = snd (List.find (fun (n, _) -> String.equal n name) editing)
let mod_ = if platform = "mac" then "⌘" else "Ctrl+"


(* ----------------------------------------------------------------
   The editor CodeMirror, as the pages see it (page_editor.ml) *)

module E = Page_editor

let cm_pos doc (p : E.pos) = pos_of doc p.line p.column
let e_pos doc pos = let line, column = place_of doc pos in { E.line; column }
let source_shown () = not (Js.truthy (Dom.get_prop (el "source") "hidden"))
let dispatch fields = ignore (Jv.call (editor ()) "dispatch" [| Jv.obj fields |])

let cm_editor : E.t = {
  selection = (fun () ->
      match open_path () with
      | Some path when source_shown () ->
        let state = Jv.get (editor ()) "state" in
        let doc = Jv.get state "doc" and main = Jv.get (Jv.get state "selection") "main" in
        Some { E.path; anchor = e_pos doc (Jv.to_int (Jv.get main "anchor"));
               head = e_pos doc (Jv.to_int (Jv.get main "head")) }
      | _ -> None);
  is_open;
  open_file = (fun path -> open_file path);
  go_to = (fun path p ->
      open_file ~line:p.line path;
      if is_open path then begin
        let pos = cm_pos (editor_doc ()) p in
        dispatch [| "selection", Jv.obj [| "anchor", Jv.of_int pos |];
                    "effects", Jv.call (Cm_jv.get "EditorView") "scrollIntoView" [| Jv.of_int pos; Jv.obj [| "y", Jv.of_string "center" |] |] |]
      end;
      App_layout.reveal "edit");
  place_caret = (fun _ p ->
      let state = Jv.get (editor ()) "state" in
      let pos = cm_pos (Jv.get state "doc") p in
      if not (List.exists (fun r -> not (Js.truthy (Jv.get r "empty")) && Jv.to_int (Jv.get r "from") <= pos && pos <= Jv.to_int (Jv.get r "to"))
                (Jv.to_list Fun.id (Jv.get (Jv.get state "selection") "ranges"))) then
        dispatch [| "selection", Jv.obj [| "anchor", Jv.of_int pos |];
                    "scrollIntoView", Jv.true'; "userEvent", Jv.of_string "select.preview" |]);
  select = (fun _ anchor head by ->
      let state = Jv.get (editor ()) "state" in
      let doc = Jv.get state "doc" in
      (* The range of a place, by character, word or line (with its end) *)
      let range_of p =
        let pos = cm_pos doc p in
        match by with
        | E.Char -> pos, pos
        | E.Word -> group_at state pos
        | E.Line ->
          let line = Jv.call doc "lineAt" [| Jv.of_int pos |] in
          Jv.to_int (Jv.get line "from"), Int.min (Jv.to_int (Jv.get line "to") + 1) (Jv.to_int (Jv.get doc "length")) in
      let from = match anchor with
        | E.Editor -> let a = Jv.to_int (Jv.get (Jv.get (Jv.get state "selection") "main") "anchor") in a, a
        | E.Place p -> range_of p in
      let to_ = range_of head in
      let anchor, end_ = if fst to_ < fst from then snd from, fst to_ else fst from, snd to_ in
      dispatch [| "selection", Jv.obj [| "anchor", Jv.of_int anchor; "head", Jv.of_int end_ |];
                  "scrollIntoView", Jv.true'; "userEvent", Jv.of_string "select.preview" |]);
  selected_text;
  read_only = (fun () -> Js.truthy (Jv.get (Jv.get (editor ()) "state") "readOnly"));
  replace_selection = (fun text kind -> replace_selection text (match kind with `Cut -> "delete.cut" | `Paste -> "input.paste"));
  edit = (fun a -> edit (E.action_name a) ());
  focus = (fun () -> if source_shown () then ignore (Jv.call (editor ()) "focus" [||]));
}

(* ----------------------------------------------------------------
   The pages and the editor (page_select.ml) *)

let pages : Page_select.t option ref = ref None
let page_select () = Option.get !pages

let go_to_source point = Page_select.go_to_source (page_select ()) point

let show_in_preview () =
  match open_path () with
  | None -> false
  | Some _ when not (source_shown ()) -> false
  | Some path -> begin
    App_layout.reveal "pdf";
    let slide = if !App_slides.slides then App_slides.slide_of_cursor () else None in
    match slide with
    | Some page -> Preview.goto (preview ()) page; true
    | None ->
      let state = Jv.get (editor ()) "state" in
      let line = Jv.to_int (Jv.get (Jv.call (Jv.get state "doc") "lineAt" [| Jv.get (Jv.get (Jv.get state "selection") "main") "head" |]) "number") in
      Page_select.show_line (page_select ()) path line
      || (notify (Jstr.concat [ path; v (Printf.sprintf ":%d is not in the preview" line) ]); false)
  end

(* Shown unless turned off, with the tags (the engines without them have
   no place of the cursor) *)
let show_cursor () =
  Option.value ~default:true (settings ()).cursor && Option.is_some (tag_index ())

let cursor_moved () = Option.iter Page_select.cursor_moved !pages

(* The place of the cursor in the preview, kept on screen when the cursor
   moves or the text changes (not when the preview scrolls) *)
let mark_cursor ?(scroll = false) () =
  match !pages with
  | None -> ()
  | Some t ->
    (* (the preview follows the cursor: no need to show its line) *)
    Dom.set_prop (el "to-preview") "hidden" (Jv.of_bool (show_cursor ()));
    if not (show_cursor ()) || Option.is_none (open_path ()) || not (source_shown ()) then Page_select.unmark t
    else
      (* the edits shown before the engine has them: the caret in them *)
      match !the_overlay with
      | Some overlay when Overlay.move_caret overlay -> ()
      | _ -> Page_select.mark ~scroll t

let setup () =
  let dots = Js.re {|^(?:\.\/+)+|} in
  Page_index.set_tags App_index.index
    (Tags.create ~resolve:(fun name -> project_file (Js.replace dots ~by:"" name)) ~edits:sent_edits ());
  let always () = true in
  let chat () = Option.is_some (shared ()) && Option.is_some !chat_place in
  let ai label question ~selection =
    Page_select.Item { label; key = None; cls = Some "ai-only"; visible = always;
                       enabled = (fun ~text ~read_only:_ -> text || not selection);
                       run = (fun () -> ask_ai (v (question ()))) } in
  let menu =
    (* (shared: the place to the chat) *)
    [ Page_select.Item { label = "Send this place to the chat"; key = None; cls = Some "chat-only"; visible = chat;
                         enabled = (fun ~text:_ ~read_only:_ -> true);
                         run = (fun () -> Option.iter (fun f -> f ()) !chat_place) };
      Page_select.Separator { cls = Some "chat-only"; visible = chat } ]
    @ Page_select.edit_items cm_editor
    (* (AI assistance, when on: the page under the pointer, the selection) *)
    @ [ Page_select.Separator { cls = Some "ai-only"; visible = always };
        ai "Check the layout of this page with AI" ~selection:false (fun () ->
            Printf.sprintf "Check the layout of page %d: is anything wrong (overfull lines, overflowing content, bad breaks, misplaced figures)? Say what, and how to fix it."
              (Page_select.menu_page (page_select ()) + 1));
        ai "Explain the selection with AI" ~selection:true (fun () -> "Explain the selected text.") ] in
  pages := Some (Page_select.create ~preview:(preview ()) ~index:App_index.index ~editor:cm_editor ~pages:(el "pages")
                   ~resolve:project_file
                   ~stale:(fun () ->
                       (* Until the engine has the changes of the text (rolled
                          back for them), the tags are those of the text
                          before: the mark stays *)
                       if not !busy then changes_untaken := false;
                       Option.is_some !debounce || !dirty || Jv.to_int (Jv.get edited "size") > 0 || !changes_untaken)
                   ~pending:(fun () -> !busy || !dirty || Option.is_some !debounce)
                   ~menu ());
  Dom.on' (el "to-preview") Ev.click (fun _ -> ignore (show_in_preview ()); ignore (Jv.call (editor ()) "focus" [||]))

let () = hooks.show_in_preview <- show_in_preview
