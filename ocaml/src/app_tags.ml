(* (A port of sections of the script of index.html.) *)

open Brr
open App


open App_index

(* Lines from 1, columns in code points *)
let high = Utf.high and low = Utf.low
let code_points s = Utf.code_points s
let place_of doc pos =
  let line = Cm.Text.line_at doc pos in
  line.number, code_points (Cm.Text.slice_string doc line.from pos)
let pos_of doc line column =
  let l = Cm.Text.line doc (Int.max 1 (Int.min line (Cm.Text.lines doc))) in
  l.from + Utf.units_of_code_points (Cm.Text.slice_string doc l.from l.to_) ~from:0 column
let editor_state () = Cm.View.state (editor ())
let editor_doc () = Cm.State.doc (editor_state ())

let project_file name = App_engine.project_file name

(* The characters of a kind (word, space, other) around the one at pos,
   which the editor's double-click selects *)
let surrogate = Js.re {|[\uDC00-\uDFFF]|}
let group_at state pos =
  let doc = Cm.State.doc state in
  let line = Cm.Text.line_at doc pos in
  let text = Cm.Text.slice_string doc line.from line.to_ and from0 = line.from in
  let kind = Cm.Editing.char_categorizer state pos in
  let len = Js.Str.length text in
  if len = 0 then pos, pos
  else begin
    (* (String.fromCodePoint(text.codePointAt(i))) *)
    let char_at i =
      Js.Str.slice text i (if high (Js.Str.code_at text i) && low (Js.Str.code_at text (i + 1)) then i + 2 else i + 1) in
    let unit_at i = Js.Str.char_at text i in
    let kind_of i = kind (char_at i) in
    let i = Int.min (pos - from0) (len - 1) in
    let i = if i > 0 && Js.test surrogate (unit_at i) then i - 1 else i in
    let k = kind_of i in
    let from = ref i and to_ = ref (i + Js.Str.length (char_at i)) in
    let stop = ref false in
    while not !stop && !from > 0 do
      let j = !from - 1 in
      let j = if j > 0 && Js.test surrogate (unit_at j) then j - 1 else j in
      if kind_of j <> k then stop := true else from := j
    done;
    while !to_ < len && kind_of !to_ = k do to_ := !to_ + Js.Str.length (char_at !to_) done;
    from0 + !from, from0 + !to_
  end

(* Editing from the preview, forwarded to the editor: the keys of copy,
   cut, paste, undo, redo and select all when the preview has the focus,
   and a menu on a right click. Undo, redo and select all run what the
   editor binds to their keys: its history, or that of Yjs for a shared
   file (which undoes only the local changes). *)
let platform =
  let p = Dom_more.platform () in
  if Js.test (Js.re "Mac|iPhone|iPad") p then "mac" else if Js.test (Js.re "Win") p then "win" else "linux"
let source_shown () = not (El.prop El.Prop.hidden (el "source"))
let editable () = Option.is_some (open_path ()) && source_shown ()
let run_key names =
  editable () &&
  Cm.Editing.run_bound (editor ()) ~platform (fun k -> List.exists (fun n -> Js.Str.equal k (v n)) names)
let selected_text () =
  let state = editor_state () in
  Jstr.concat ~sep:(Cm.State.line_break state)
    (List.filter_map (fun r -> if Cm.Selection.empty r then None
                       else Some (Cm.State.slice_doc state (Cm.Selection.from r) (Cm.Selection.to_ r)))
       (Cm.Selection.ranges (Cm.State.selection state)))
let replace_selection text user_event =
  if editable () && not (Cm.Editing.read_only (editor_state ())) then
    Cm.Editing.replace_selection (editor ()) text ~user_event
(* A key typed in the preview window (its own, which the browser keeps
   focused): typed in the editor. The command the editor binds to it, as
   CodeMirror's keymaps name keys ("Shift-Mod-z": modifiers, then the key;
   a character matches without Shift), else a character inserted. Not the
   keys that move in the preview (arrows, pages, Home, End), nor those
   that compose a character (dead keys): false, for the page. *)
let not_typed = [ "ArrowLeft"; "ArrowRight"; "ArrowUp"; "ArrowDown"; "PageUp"; "PageDown"; "Home"; "End";
                  "Escape"; "Tab"; "Dead"; "Process"; "Unidentified"; "Shift"; "Control"; "Alt"; "AltGraph";
                  "Meta"; "CapsLock"; "Compose" ]
let type_key (e : Ev.Keyboard.t) =
  let key = Jstr.to_string (Ev.Keyboard.key e) in
  let ctrl = Ev.Keyboard.ctrl_key e and meta = Ev.Keyboard.meta_key e
  and alt = Ev.Keyboard.alt_key e and shift = Ev.Keyboard.shift_key e in
  let char = Js.Str.length (Ev.Keyboard.key e) <= 2 && (String.length key = 1 || Char.code key.[0] >= 0x80) in
  if not (editable ()) || List.exists (String.equal key) not_typed || String.length key = 0 then false
  else begin
    let name = if key = " " then "Space" else key in
    let mac = platform = "mac" in
    let bound b =
      let b = Jstr.to_string b in
      let n = String.length b in
      let k, mods =
        if n >= 2 && b.[n - 1] = '-' && b.[n - 2] = '-' then "-", String.sub b 0 (n - 2)
        else match String.rindex_opt b '-' with
          | Some i when i < n - 1 -> String.sub b (i + 1) (n - i - 1), String.sub b 0 i
          | _ -> b, "" in
      let mods = if mods = "" then [] else String.split_on_char '-' mods in
      let has names = List.exists (fun m -> List.exists (String.equal m) names) mods in
      let mod_ = has [ "Mod" ] in
      let b_ctrl = has [ "Ctrl"; "Control"; "c" ] || (mod_ && not mac)
      and b_meta = has [ "Cmd"; "Meta"; "m" ] || (mod_ && mac)
      and b_alt = has [ "Alt"; "a" ] and b_shift = has [ "Shift"; "s" ] in
      let same_key = if String.length k = 1 && String.length name = 1
        then String.equal (String.lowercase_ascii k) (String.lowercase_ascii name) else String.equal k name in
      same_key && b_ctrl = ctrl && b_meta = meta && b_alt = alt && (b_shift = shift || (char && shift && not b_shift)) in
    if Cm.Editing.run_bound (editor ()) ~platform (fun b -> bound b) then true
    else if char && not ctrl && not meta then (replace_selection (Ev.Keyboard.key e) "input.type"; true)
    else false
  end

let clipboard () = Brr_io.Clipboard.of_navigator G.navigator
let write_clipboard text : bool Fut.t =
  Fut.map (function
      | Ok _ -> true
      | Error _ -> notify_error (v "The browser refused to copy: use the keyboard (Ctrl+C) instead"); false)
    (Fut_result.guard (fun () -> Brr_io.Clipboard.write_text (clipboard ()) text))
let editing = [
  "cut", (fun () -> let t = selected_text () in
           if not (Jstr.is_empty t) then
             ignore (Fut.map (fun ok -> if ok then replace_selection Jstr.empty "delete.cut") (write_clipboard t)));
  "copy", (fun () -> let t = selected_text () in if not (Jstr.is_empty t) then ignore (write_clipboard t));
  "paste", (fun () ->
      ignore (Fut.map (function
          | Ok text -> replace_selection text "input.paste"
          | Error _ -> notify_error (v "The browser refused to paste: use the keyboard (Ctrl+V) instead"))
          (Fut_result.guard (fun () -> Brr_io.Clipboard.read_text (clipboard ())))));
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

(* (a file opened for the preview: see opening_from_preview) *)
let from_preview = ref false
let opening_from_preview () = !from_preview

(* The file and line (from 1) of the cursor, if a file is open *)
let cursor_line () =
  match open_path () with
  | Some path when source_shown () ->
    let state = editor_state () in
    let doc = Cm.State.doc state in
    Some (path, (Cm.Text.line_at doc (Cm.Selection.head (Cm.Selection.main (Cm.State.selection state)))).number)
  | _ -> None

let cm_editor : E.t = {
  selection = (fun () ->
      match open_path () with
      | Some path when source_shown () ->
        let state = editor_state () in
        let doc = Cm.State.doc state and main = Cm.Selection.main (Cm.State.selection state) in
        Some { E.path; anchor = e_pos doc (Cm.Selection.anchor main); head = e_pos doc (Cm.Selection.head main) }
      | _ -> None);
  is_open;
  open_file = (fun path ->
      from_preview := true;
      Fun.protect ~finally:(fun () -> from_preview := false) (fun () -> open_file path));
  go_to = (fun path p ->
      open_file ~line:p.line path;
      if is_open path then begin
        let pos = cm_pos (editor_doc ()) p in
        Cm.View.dispatch ~anchor:pos ~effects:[ Cm.View.scroll_into_view ~y:"center" pos ] (editor ())
      end;
      App_layout.reveal "edit");
  place_caret = (fun _ p ->
      let state = editor_state () in
      let pos = cm_pos (Cm.State.doc state) p in
      if not (List.exists (fun r -> not (Cm.Selection.empty r) && Cm.Selection.from r <= pos && pos <= Cm.Selection.to_ r)
                (Cm.Selection.ranges (Cm.State.selection state))) then
        Cm.View.dispatch ~anchor:pos ~scroll_into_view:true ~user_event:"select.preview" (editor ()));
  select = (fun _ anchor head by ->
      let state = editor_state () in
      let doc = Cm.State.doc state in
      (* The range of a place, by character, word or line (with its end) *)
      let range_of p =
        let pos = cm_pos doc p in
        match by with
        | E.Char -> pos, pos
        | E.Word -> group_at state pos
        | E.Line ->
          let line = Cm.Text.line_at doc pos in
          line.from, Int.min (line.to_ + 1) (Cm.Text.length doc) in
      let from = match anchor with
        | E.Editor -> let a = Cm.Selection.anchor (Cm.Selection.main (Cm.State.selection state)) in a, a
        | E.Place p -> range_of p in
      let to_ = range_of head in
      let anchor, end_ = if fst to_ < fst from then snd from, fst to_ else fst from, snd to_ in
      Cm.View.dispatch ~anchor ~head:end_ ~scroll_into_view:true ~user_event:"select.preview" (editor ()));
  selected_text;
  read_only = (fun () -> Cm.Editing.read_only (editor_state ()));
  replace_selection = (fun text kind -> replace_selection text (match kind with `Cut -> "delete.cut" | `Paste -> "input.paste"));
  edit = (fun a -> edit (E.action_name a) ());
  focus = (fun () -> if source_shown () then Cm.View.focus (editor ()));
}

(* ----------------------------------------------------------------
   The pages and the editor (page_select.ml) *)

(* Ctrl-click in the pages: the stack of the glyph there, a line by frame
   (its place, else the file of the clock), to go to; but in the release,
   the tag and the offset in the file too. The files of the distribution
   are fetched first, their places then known, shown read only. *)
let show_stack_now texts (frames : Tags.frame list) (target : Tags.place option) x y =
  (* (the column in bytes of an offset, for the view of a file of the
     distribution) *)
  let byte_column file offset =
    match List.find_opt (fun (n, _) -> Js.Str.equal n file) texts with
    | None -> 0
    | Some (_, data) ->
      let start = ref (Int.min offset (Brr.Tarray.length data)) in
      while !start > 0 && (let c = Uint8.get data (!start - 1) in c <> 10 && c <> 13) do decr start done;
      offset - !start in
  let is_target (p : Tags.place) = match target with
    | Some q -> Js.Str.equal p.file q.file && p.line = q.line && p.column = q.column
    | None -> false in
  let marked = ref false in
  let kind = function Tags.Glyph -> "text" | Call -> "macro" | Input -> "input" in
  Context_menu.open_ (List.map (fun (f : Tags.frame) ->
      let where, go = match f.at, f.file with
        | Some p, _ when not (has_file p.file) ->
          Printf.sprintf "%s:%d:%d" (Jstr.to_string p.file) p.line (p.column + 1),
          (fun () -> App.show_bundle_file ~name:Jstr.empty ~path:(Jstr.append (v "bundle://") p.file)
              ~line:p.line ~column:(byte_column p.file f.offset))
        | Some p, _ ->
          let path = project_file p.file in
          Printf.sprintf "%s:%d:%d" (Jstr.to_string path) p.line (p.column + 1),
          (fun () -> cm_editor.go_to path { E.line = p.line; column = p.column })
        | None, Some file when App_layout.is_release () -> Jstr.to_string (Path.basename file), ignore
        | None, Some file -> Printf.sprintf "%s @%d" (Jstr.to_string file) f.offset, ignore
        | None, None -> "?", ignore in
      (* (→ the frame a click goes to) *)
      let arrow = match f.at with
        | Some p when not !marked && is_target p -> marked := true; "→ "
        | _ -> "   " in
      let tag = if App_layout.is_release () then "" else Printf.sprintf "  (tag %d)" f.tag in
      Some (Printf.sprintf "%s%s  %s%s" arrow (kind f.kind) where tag, go)) frames) x y

let show_stack (frames : Tags.frame list) target x y =
  (* (each file once) *)
  let wanted = List.sort_uniq Js.Str.compare (List.filter_map (fun (f : Tags.frame) ->
      match f.at, f.file with
      | None, Some file when f.offset >= 0 && not (has_file file) -> Some file
      | _ -> None) frames) in
  let rec fetch acc = function
    | [] -> Fut.return acc
    | file :: rest ->
      Fut.bind (App.bundle_file file) (fun data ->
          fetch (match data with Some d -> (file, d) :: acc | None -> acc) rest) in
  Fut.await (fetch [] wanted) (fun texts ->
      let frames = List.map (fun (f : Tags.frame) ->
          match f.at, f.file with
          | None, Some file ->
            (match List.find_opt (fun (n, _) -> Js.Str.equal n file) texts with
             | Some (_, data) -> { f with at = Tags.place_at file (Source_text.of_bytes data) f.offset }
             | None -> f)
          | _ -> f) frames in
      show_stack_now texts frames target x y)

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
      let state = editor_state () in
      let line = (Cm.Text.line_at (Cm.State.doc state) (Cm.Selection.head (Cm.Selection.main (Cm.State.selection state)))).number in
      Page_select.show_line (page_select ()) path line
      || (notify (Jstr.concat [ path; v (Printf.sprintf ":%d is not in the preview" line) ]); false)
  end

(* Shown unless turned off, with the tags (the engines without them have
   no place of the cursor) *)
let show_cursor () =
  Settings.get (settings ()) Settings.cursor && Option.is_some (tag_index ())

let cursor_moved () = Option.iter Page_select.cursor_moved !pages

(* The place of the cursor in the preview, kept on screen when the cursor
   moves or the text changes (not when the preview scrolls) *)
let mark_cursor ?(scroll = false) () =
  match !pages with
  | None -> ()
  | Some t ->
    (* (the preview follows the cursor: no need to show its line) *)
    El.set_prop El.Prop.hidden (show_cursor ()) (el "to-preview");
    if not (show_cursor ()) || Option.is_none (open_path ()) || not (source_shown ()) then Page_select.unmark t
    else
      (* the edits shown before the engine has them: the caret in them *)
      (* (scrolled to as the mark: when asked, or the cursor moved since) *)
      match !the_overlay with
      | Some overlay when Overlay.move_caret ~scroll:(scroll || Page_select.moved t) overlay -> Page_select.scrolled t
      | _ -> Page_select.mark ~scroll t

(* Why the caret is or is not in the preview, in words (the console:
   texpresso.caretState()) *)
let caret_state () =
  let p = Printf.sprintf in
  let lines = [
    p "show the cursor: %b, a file open: %b, the editor shown: %b"
      (show_cursor ()) (Option.is_some (open_path ())) (source_shown ());
    p "overlay: %s" (match !the_overlay with Some o -> Overlay.state o | None -> "none");
    p "busy: %b, dirty: %b, debounce: %b, edited (not saved): %d, changes untaken: %b"
      !busy !dirty (Timer.pending debounce) (Js_set.length edited) !changes_untaken ] in
  let lines = match !pages with Some t -> lines @ Page_select.explain t | None -> lines @ [ "no page select" ] in
  Jstr.v (String.concat "\n" lines)

let setup () =
  let dots = Js.re {|^(?:\.\/+)+|} in
  Clock_log.set_resolve clock_log (fun name -> project_file (Js.replace dots ~by:"" name));
  Clock_log.set_edits clock_log sent_edits;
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
                   ~shown:(fun path -> not (App_files.is_hidden path))
                   ~stale:(fun path ->
                       (* (the tags of the text before: the mark stays) *)
                       changes_pending_in path)
                   ~pending:(fun () -> !busy || !dirty || Timer.pending debounce)
                   ~menu ~on_stack:show_stack ());
  Dom.on' (el "to-preview") Ev.click (fun _ -> ignore (show_in_preview ()); Cm.View.focus (editor ()));
  (* Ctrl-click (or ⌘-click) in the editor: the caret there, and the stack
     of its glyph in the pages (instead of another cursor; on a Mac,
     instead of the menu of a right click) *)
  let ed = editor () in
  let stack_click m =
    Ev.Mouse.button m = 0 && (Ev.Mouse.ctrl_key m || Ev.Mouse.meta_key m) && not (Ev.Mouse.alt_key m)
    && Option.is_some (tag_index ()) in
  let capture = Ev.listen_opts ~capture:true () in
  Dom.on' ~opts:capture (Cm.View.dom ed) App.contextmenu (fun e ->
      if stack_click (Ev.as_type e) then Ev.prevent_default e);
  Dom.on' ~opts:capture (Cm.View.dom ed) Ev.pointerdown (fun e ->
      let m = Ev.Pointer.as_mouse (Ev.as_type e) in
      if stack_click m then begin
        let x = Ev.Mouse.client_x m and y = Ev.Mouse.client_y m in
        match Cm.View.pos_at_coords ed ~x ~y with
        | None -> ()
        | Some pos ->
          Ev.prevent_default e; Ev.stop_propagation e;
          Cm.View.dispatch ~anchor:pos ~user_event:"select.pointer" ed;
          Cm.View.focus ed;
          ignore (Fut.map (function
              | Some (frames, target) -> show_stack frames target x y
              | None -> notify (v "This place is not in the preview"))
              (Page_select.caret_stack (page_select ())))
      end)

let () = hooks.show_in_preview <- show_in_preview
