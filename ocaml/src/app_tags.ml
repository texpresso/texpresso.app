(* Tags (tags.ml): with the retcon engine, the exact places of the glyphs,
   for the caret and the selection in the preview, and the character under
   a click, the pages of a line. The engines without them have none of
   this. Here too: the selection made from the preview, editing from the
   preview (its keys and menu), the place of the cursor in the preview.

   (A port of sections of the script of index.html.) *)

open Brr
open App

let ( let* ) = Sync.( let* )
let ok = Sync.ok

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
  let l = Jv.call doc "line" [| Jv.of_int (max 1 (min line lines)) |] in
  let text = Jv.to_jstr (Jv.get l "text") in
  let n = Jstr.length text in
  let rec go i column =
    if i >= n || column <= 0 then i
    else go (if high (Js.Str.code_at text i) && i + 1 < n && low (Js.Str.code_at text (i + 1)) then i + 2 else i + 1) (column - 1) in
  Jv.to_int (Jv.get l "from") + go 0 column
let editor_doc () = Jv.get (Jv.get (editor ()) "state") "doc"

let project_file name = App_engine.project_file name

(* The source of a point of the preview (index, x, y in bp), opened *)
let go_to_source (index, x, y) =
  match tag_index () with
  | None -> ()
  | Some tags ->
    ignore (Fut.map (fun glyphs ->
        match Tags.source_at tags glyphs x y text_of with
        | None -> ()
        | Some found ->
          let path = project_file found.file in
          let line = found.line in
          open_file ~line path;
          if strict (open_path ()) (Jv.of_jstr path) then begin
            let pos = pos_of (editor_doc ()) line found.column in
            ignore (Jv.call (editor ()) "dispatch" [| Jv.obj [|
                "selection", Jv.obj [| "anchor", Jv.of_int pos |];
                "effects", Jv.call (Cm.get "EditorView") "scrollIntoView" [| Jv.of_int pos; Jv.obj [| "y", Jv.of_string "center" |] |] |] |])
          end;
          reveal "edit")
        (page_glyphs index))

let point_at x y = Preview.point_at (preview ()) x y

let to_source x y =
  match point_at x y with
  | None -> false
  | Some point -> go_to_source point; true

(* Where the caret was drawn, or where the preview was clicked last: of
   the places of a text written several times, the caret takes the one
   nearest it *)
let caret_hint : Tags.hint option ref = ref None

(* The place at a point of the preview, and the path of its file in the
   project. With caret, between two characters (as a click places the
   caret), otherwise of the character there *)
let caret_at ?(caret = true) point : (Tags.place * Jstr.t) option Fut.t =
  match point, tag_index () with
  | Some (index, x, y), Some tags ->
    Fut.map (fun glyphs ->
        match Tags.source_at ~caret tags glyphs x y text_of with
        | Some found ->
          caret_hint := Some { page = index; x; y };
          Some (found, project_file found.file)
        | None -> None)
      (page_glyphs index)
  | _ -> Fut.return None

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
    let i = min (pos - from0) (len - 1) in
    let i = if i > 0 && Js.test surrogate (unit_at i) then i - 1 else i in
    let k = kind_of i in
    let from = ref i and to_ = ref (i + Jv.to_int (Jv.get (char_at i) "length")) in
    let stop = ref false in
    while not !stop && !from > 0 do
      let j = !from - 1 in
      let j = if j > 0 && Js.test surrogate (unit_at j) then j - 1 else j in
      if not (strict (kind_of j) k) then stop := true else from := j
    done;
    while !to_ < len && strict (kind_of !to_) k do to_ := !to_ + Jv.to_int (Jv.get (char_at !to_) "length") done;
    from0 + !from, from0 + !to_
  end

(* The range of a place in the editor, by unit (1 character, 2 word, 3
   line, with its end) *)
let range_of (place : Tags.place) unit =
  let state = Jv.get (editor ()) "state" in
  let doc = Jv.get state "doc" in
  let pos = pos_of doc place.line place.column in
  if unit = 2 then group_at state pos
  else if unit = 3 then
    let line = Jv.call doc "lineAt" [| Jv.of_int pos |] in
    Jv.to_int (Jv.get line "from"), min (Jv.to_int (Jv.get line "to") + 1) (Jv.to_int (Jv.get doc "length"))
  else pos, pos

type drag = {
  id : Jv.t; x : float; y : float; point : int * float * float;
  mutable unit : int; mutable moved : bool; mutable extend : bool;
  anchor_path : Jv.t; anchor_pos : int;
  mutable place : (Tags.place * Jstr.t) option; mutable seq : int; mutable frame : Jv.t;
  mutable pressed : bool; mutable cancelled : bool }
let drag : drag option ref = ref None
let is_drag d = match !drag with Some x -> x == d | None -> false

(* The selection of a drag, to the place head: from the range of its start
   (or the anchor of the editor, with Shift) to that of head *)
let select_to d ((head, head_path) : Tags.place * Jstr.t) =
  let head_path = Jv.of_jstr head_path in
  let place_path () = match d.place with Some (_, p) -> Jv.of_jstr p | None -> Jv.undefined in
  let go =
    if not (strict head_path (open_path ())) then begin
      if d.extend || not (strict head_path (place_path ())) then false
      else begin
        ignore (call "openFile" [| head_path |]);
        strict (open_path ()) head_path
      end
    end else true in
  if go && (if d.extend then strict d.anchor_path head_path else strict (place_path ()) head_path) then begin
    let from = if d.extend then d.anchor_pos, d.anchor_pos else range_of (fst (Option.get d.place)) d.unit in
    let to_ = range_of head d.unit in
    let anchor, end_ = if fst to_ < fst from then snd from, fst to_ else fst from, snd to_ in
    ignore (Jv.call (editor ()) "dispatch" [| Jv.obj [|
        "selection", Jv.obj [| "anchor", Jv.of_int anchor; "head", Jv.of_int end_ |];
        "scrollIntoView", Jv.true'; "userEvent", Jv.of_string "select.preview" |] |])
  end

(* The text cursor over the text that clicks place the caret in: a glyph
   with a place in the project, the pointer level with it and less than a
   space away (words of a line make one area). Links keep the hand (an
   inline style of the preview), the rest the arrow *)
let hover_x = ref 0. and hover_y = ref 0. and hover_frame = ref (Jv.of_int 0)
let rec over_text x y =
  match tag_index () with
  | None -> false
  | Some tags ->
    match point_at x y with
    | None -> false
    | Some (index, px, py) ->
      current_glyphs ();
      match Hashtbl.find_opt glyphs_now index with
      | None ->
        ignore (Fut.map (fun _ -> hover_at !hover_x !hover_y) (page_glyphs index));
        false
      | Some glyphs ->
        let space = 4. and pad = 1. in (* bp *)
        Array.exists (fun (g : Tags.glyph) ->
            py >= g.y0 -. pad && py <= g.y1 +. pad && px >= g.x0 -. space && px <= g.x1 +. space
            && Tags.place_of_glyph tags g text_of <> None)
          glyphs
and hover_at x y =
  hover_x := x; hover_y := y;
  caf !hover_frame;
  hover_frame := raf (fun () -> El.set_class (v "over-text") (!drag <> None || over_text x y) (el "pages"))

let pressed d =
  if not (d.pressed || d.cancelled) then begin
    d.pressed <- true;
    ignore (Fut.map (fun place ->
        (* (a quick click may be over: drag None) *)
        match place with
        | Some place when is_drag d || !drag = None ->
          d.place <- Some place;
          if not d.moved then select_to d place
        | _ -> ())
        (caret_at ~caret:(d.unit = 1) (Some d.point)))
  end

(* Editing from the preview, forwarded to the editor: the keys of copy,
   cut, paste, undo, redo and select all when the preview has the focus,
   and a menu on a right click. Undo, redo and select all run what the
   editor binds to their keys: its history, or that of Yjs for a shared
   file (which undoes only the local changes). *)
let platform =
  let p = Jv.to_jstr (Jv.get (Jv.get Jv.global "navigator") "platform") in
  if Js.test (Js.re "Mac|iPhone|iPad") p then "mac" else if Js.test (Js.re "Win") p then "win" else "linux"
let editable () = Js.truthy (open_path ()) && not (Js.truthy (Dom.get_prop (el "source") "hidden"))
let run_key names =
  editable () &&
  let ed = editor () in
  List.exists (fun bindings ->
      List.exists (fun b ->
          let k = Jv.get b platform in
          let k = if Js.truthy k then k else Jv.get b "key" in
          List.exists (fun n -> strict k (Jv.of_string n)) names
          && (let run = Jv.get b "run" in not (Jv.is_none run) && Js.truthy (Jv.apply run [| ed |])))
        (Jv.to_list Fun.id bindings))
    (Jv.to_list Fun.id (Jv.call (Jv.get ed "state") "facet" [| Cm.get "keymap" |]))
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
let notify_error text = ignore (call "notify" [| Jv.of_string text; Jv.true' |])
let clipboard () = Jv.get (Jv.get Jv.global "navigator") "clipboard"
let write_clipboard text : bool Fut.t =
  Fut.map (function
      | Ok _ -> true
      | Error _ -> notify_error "The browser refused to copy: use the keyboard (Ctrl+C) instead"; false)
    (Sync.guard (fun () -> Sync.await_js (Jv.call (clipboard ()) "writeText" [| Jv.of_jstr text |])))
let editing = [
  "cut", (fun () -> let t = selected_text () in
           if not (Jstr.is_empty t) then
             ignore (Fut.map (fun ok -> if ok then replace_selection Jstr.empty "delete.cut") (write_clipboard t)));
  "copy", (fun () -> let t = selected_text () in if not (Jstr.is_empty t) then ignore (write_clipboard t));
  "paste", (fun () ->
      ignore (Fut.map (function
          | Ok text -> replace_selection (Jv.to_jstr text) "input.paste"
          | Error _ -> notify_error "The browser refused to paste: use the keyboard (Ctrl+V) instead")
          (Sync.guard (fun () -> Sync.await_js (Jv.call (clipboard ()) "readText" [||])))));
  "undo", (fun () -> ignore (run_key [ "Mod-z" ]));
  "redo", (fun () -> ignore (run_key [ "Mod-y"; "Mod-Shift-z"; "Ctrl-Shift-z" ]));
  "selectAll", (fun () -> ignore (run_key [ "Mod-a" ])) ]
(* (as the script's: cut, copy and paste give promises) *)
let editing_js = Jv.obj (Array.of_list (List.map (fun (k, f) ->
    k, Jv.callback ~arity:1 (fun _ ->
        match k with
        | "undo" -> Jv.of_bool (run_key [ "Mod-z" ])
        | "redo" -> Jv.of_bool (run_key [ "Mod-y"; "Mod-Shift-z"; "Ctrl-Shift-z" ])
        | "selectAll" -> Jv.of_bool (run_key [ "Mod-a" ])
        | _ -> f (); Jv.call (Jv.get Jv.global "Promise") "resolve" [||])) editing))
let mod_ = if platform = "mac" then "⌘" else "Ctrl+"

let xdv_rect (r : Tags.rect) : Xdv.rect = { x0 = r.x0; x1 = r.x1; y0 = r.y0; y1 = r.y1 }

let show_in_preview () =
  let path = open_path () in
  if not (Js.truthy path) || Js.truthy (Dom.get_prop (el "source") "hidden") then false
  else begin
    let path = Jv.to_jstr path in
    reveal "pdf";
    let slide = if !App_slides.slides then App_slides.slide_of_cursor () else None in
    match slide with
    | Some page -> Preview.goto (preview ()) page; true
    | None ->
      let state = Jv.get (editor ()) "state" in
      let line = Jv.to_int (Jv.get (Jv.call (Jv.get state "doc") "lineAt" [| Jv.get (Jv.get (Jv.get state "selection") "main") "head" |]) "number") in
      match preview_at path line with
      | None -> notify (Jstr.concat [ path; v (Printf.sprintf ":%d is not in the preview" line) ]); false
      | Some page ->
        (* the glyphs of the line, or the page *)
        ignore (Fut.map (fun glyphs ->
            let rects = match !tags with
              | Some tags -> Tags.range_rects tags glyphs path line 0 (line + 1) 0 text_of
              | None -> [] in
            let pages = (viewer ()).doc.pages in
            let w, h = if page < Array.length pages then pages.(page).size.width, pages.(page).size.height else 0., 0. in
            Preview.highlight (preview ()) page
              (if rects <> [] then List.map xdv_rect rects else [ { Xdv.x0 = 0.; y0 = 0.; x1 = w; y1 = h } ]))
            (page_glyphs page));
        true
  end

(* The place of the cursor in the preview, kept on screen when the cursor
   moves or the text changes (not when the preview scrolls) *)
let cursor_moved = ref false (* since the preview last scrolled to the mark *)
let mark_request = ref 0
(* Shown unless turned off, with the tags (the engines without them have
   no place of the cursor) *)
let show_cursor () =
  let c = Jv.get (settings ()) "cursor" in
  (Jv.is_none c || Js.truthy c) && tag_index () <> None

(* Until the engine has the changes of the text (rolled back for them),
   the tags are those of the text before: the mark stays *)
let changes_untaken = ref false (* changes sent, the engine not rolled back for them *)

(* The mark with the pages laid out, or the pages it needs *)
let mark_tags_now scroll =
  if not (Js.truthy (get "busy")) then changes_untaken := false;
  if Js.truthy (get "debounce") || Js.truthy (get "dirty") || Jv.to_int (Jv.get (get "edited") "size") > 0 || !changes_untaken then None
  else match !tags with
    | None -> None
    | Some tags ->
    current_glyphs ();
    let state = Jv.get (editor ()) "state" in
    let doc = Jv.get state "doc" and main = Jv.get (Jv.get state "selection") "main" in
    let head = Jv.to_int (Jv.get main "head") and anchor = Jv.to_int (Jv.get main "anchor") in
    let line, column = place_of doc head and path = Jv.to_jstr (open_path ()) in
    let preview = preview () in
    let count = Preview.count preview in
    let near = match preview_at path line with Some p -> p | None -> preview.current in
    (* (the page of the hint first: the text may be there too) *)
    let hint = match !caret_hint with None -> [] | Some h -> [ h.page ] in
    let order = List.fold_left (fun acc i -> if List.mem i acc then acc else acc @ [ i ]) [] (hint @ [ near; near - 1; near + 1 ]) in
    let order = List.filter (fun i -> i >= 0 && i < count) order in
    let missing l = List.filter (fun i -> not (Hashtbl.mem glyphs_now i)) l in
    let pages_of l = List.map (fun i -> { Tags.index = i; glyphs = Hashtbl.find glyphs_now i }) l in
    let caret_of l = Tags.caret ?hint:!caret_hint tags (pages_of l) path line column text_of in
    let exact = function Some (c : Tags.caret) -> c.exact | None -> false in
    if missing order <> [] then Some (missing order)
    else begin
      let caret = caret_of order in
      let result =
        if exact caret then `Caret caret
        else
          let rest = List.filter (fun i -> not (List.mem i order)) (List.init count Fun.id) in
          if missing rest <> [] then `Missing (missing rest)
          else
            let all = caret_of (order @ rest) in
            `Caret (if all <> None && (caret = None || exact all) then all else caret) in
      match result with
      | `Missing l -> Some l
      | `Caret caret ->
        (* While the engine works, the place may not be in the pages yet *)
        if (Js.truthy (get "busy") || Js.truthy (get "dirty") || Js.truthy (get "debounce")) && not (exact caret) then None
        else match caret with
          | None -> Preview.mark preview None []; None
          | Some caret ->
            let rects = ref caret.rects and kind = ref "caret" in
            if anchor <> head then begin
              let l0, c0 = place_of doc (min anchor head) and l1, c1 = place_of doc (max anchor head) in
              let selected = Tags.range_rects tags (Hashtbl.find glyphs_now caret.page) path l0 c0 l1 c1 text_of in
              if selected <> [] then (rects := selected; kind := "selection")
            end;
            Preview.mark ~scroll:(scroll || !cursor_moved) ~kind:!kind ~focus:(List.map xdv_rect caret.rects)
              preview (Some caret.page) (List.map xdv_rect !rects);
            (match caret.rects with
             | c :: _ -> caret_hint := Some { page = caret.page; x = c.x0; y = (c.y0 +. c.y1) /. 2. }
             | [] -> ());
            cursor_moved := false;
            None
    end

(* The mark with the tags: the caret, or the selection on the page of its
   head. The pages showing its line are searched first. It is placed at
   once when these pages are laid out (glyphs_now), in particular from
   on_draw: with the page drawn, on the same frame. *)
let mark_tags scroll request : unit Fut.t =
  (* pages laid out each time: a bound in case the output changes *)
  let rec try_ tries =
    if tries >= 4 then Fut.return ()
    else match mark_tags_now scroll with
      | None -> Fut.return ()
      | Some missing ->
        Fut.bind (Fut.of_list (List.map page_glyphs missing)) (fun _ ->
            if request <> !mark_request then Fut.return () else try_ (tries + 1)) in
  try_ 0

let mark_cursor ?(scroll = false) () =
  incr mark_request;
  (* (the preview follows the cursor: no need to show its line) *)
  Dom.set_prop (el "to-preview") "hidden" (Jv.of_bool (show_cursor ()));
  if not (show_cursor ()) || not (Js.truthy (open_path ())) || Js.truthy (Dom.get_prop (el "source") "hidden") then
    Preview.mark (preview ()) None []
  else
    (* the edits shown before the engine has them: the caret in them *)
    match !the_overlay with
    | Some overlay when Overlay.move_caret overlay -> ()
    | _ -> ignore (mark_tags scroll !mark_request)

let listen ?options target name f =
  ignore (Jv.call target "addEventListener"
            (Array.append [| Jv.of_string name; Jv.callback ~arity:1 (fun e -> f e; Jv.undefined) |]
               (match options with Some o -> [| o |] | None -> [||])))
let passive = Jv.obj [| "passive", Jv.true' |]
let client e = Jv.to_float (Jv.get e "clientX"), Jv.to_float (Jv.get e "clientY")

(* The menu of the preview *)
let preview_menu = lazy (Dom.el "div")
let menu_page = ref 0
let close_preview_menu () = Dom.set_prop (Lazy.force preview_menu) "hidden" Jv.true'

(* A right click outside the selection first puts the caret there, as in
   the editor. Over a link, or without a text file, the browser's menu. *)
let open_preview_menu e =
  let x, y = client e in
  let preview = preview () in
  if editable () && Preview.link_at preview x y = None then begin
    ignore (Jv.call e "preventDefault" [||]);
    ignore (Fut.map (fun place ->
        let ed = editor () in
        (match place with
        | Some ((place : Tags.place), path) when strict (Jv.of_jstr path) (open_path ()) ->
          let state = Jv.get ed "state" in
          let pos = pos_of (Jv.get state "doc") place.line place.column in
          if not (List.exists (fun r -> not (Js.truthy (Jv.get r "empty")) && Jv.to_int (Jv.get r "from") <= pos && pos <= Jv.to_int (Jv.get r "to"))
                    (Jv.to_list Fun.id (Jv.get (Jv.get state "selection") "ranges"))) then
            ignore (Jv.call ed "dispatch" [| Jv.obj [| "selection", Jv.obj [| "anchor", Jv.of_int pos |];
                                                       "scrollIntoView", Jv.true'; "userEvent", Jv.of_string "select.preview" |] |])
        | _ -> ());
        let text = not (Jstr.is_empty (selected_text ())) and read_only = Js.truthy (Jv.get (Jv.get ed "state") "readOnly") in
        menu_page := (match point_at x y with Some (index, _, _) -> index | None -> preview.current);
        let menu = Lazy.force preview_menu in
        List.iter (fun b ->
            let action = Option.map Jstr.to_string (Dom.data b "action") in
            let disabled = match action with
              | Some "cut" -> not text || read_only
              | Some "copy" -> not text
              | Some "paste" -> read_only
              | _ -> (match Dom.data b "ai" with Some a when Jstr.equal a (v "selection") -> not text | _ -> false) in
            Dom.set_prop b "disabled" (Jv.of_bool disabled))
          (Dom.query_all menu "button");
        Dom.set_prop menu "hidden" Jv.false';
        let w = num (Dom.get_prop menu "offsetWidth") and h = num (Dom.get_prop menu "offsetHeight") in
        let iw = num (Jv.get Jv.global "innerWidth") and ih = num (Jv.get Jv.global "innerHeight") in
        let cx = x and cy = y in
        let px f = Jv.of_jstr (Jstr.append (str (Jv.of_float f)) (v "px")) in
        let style = Jv.get (El.to_jv menu) "style" in
        Jv.set style "left" (px (Float.max 4. (Float.min cx (iw -. w -. 4.))));
        Jv.set style "top" (px (Float.max 4. (if cy +. h +. 4. > ih then cy -. h else cy)));
        Option.iter (fun b -> ignore (Jv.call (El.to_jv b) "focus" [| Jv.obj [| "preventScroll", Jv.true' |] |]))
          (Dom.query menu "button:not(:disabled)"))
        (caret_at (point_at x y)))
  end

let setup () =
  let dots = Js.re {|^(?:\.\/+)+|} in
  tags := Some (Tags.create ~resolve:(fun name -> project_file (Js.replace dots ~by:"" name))
                  ~edits:(Edits.of_js (get "sentEdits")) ());
  let pages = El.to_jv (el "pages") in
  (* With the tags, the editor's selection is made from the preview, as in
     the editor: a click puts the caret at the character clicked, a
     double-click selects the word, a triple-click the line, and a drag
     from there extends the selection by characters, words or lines; Shift
     extends the selection of the editor. With a mouse or a pen: on touch
     screens, the preview scrolls, and a long press goes to the source.
     Links: a click puts the caret too, a double-click follows them (see
     preview.ml). Without the tags, a double-click goes to the source. *)
  listen pages "dblclick" (fun e ->
      let x, y = client e in
      if Preview.link_at (preview ()) x y = None then
        if !drag <> None || tag_index () <> None then ignore (Jv.call e "preventDefault" [||])
        else if to_source x y then ignore (Jv.call e "preventDefault" [||]));
  listen ~options:passive pages "pointermove" (fun e ->
      if not (strict (Jv.get e "pointerType") (Jv.of_string "touch")) then let x, y = client e in hover_at x y);
  listen pages "pointerleave" (fun _ -> caf !hover_frame; El.set_class (v "over-text") false (el "pages"));
  listen pages "pointerdown" (fun e ->
      drag := None;
      let b k = Js.truthy (Jv.get e k) in
      if Jv.to_int (Jv.get e "button") = 0 && not (strict (Jv.get e "pointerType") (Jv.of_string "touch"))
         && not (b "ctrlKey" || b "metaKey" || b "altKey") && tag_index () <> None then begin
        let x, y = client e in
        match point_at x y with
        | None -> ()
        | Some point ->
          let d = { id = Jv.get e "pointerId"; x; y; point; unit = 1; moved = false; extend = b "shiftKey";
                    anchor_path = open_path ();
                    anchor_pos = Jv.to_int (Jv.get (Jv.get (Jv.get (Jv.get (editor ()) "state") "selection") "main") "anchor");
                    place = None; seq = 0; frame = Jv.of_int 0; pressed = false; cancelled = false } in
          drag := Some d;
          ignore (Jv.call pages "setPointerCapture" [| Jv.get e "pointerId" |]);
          (* the mouse event that follows has the number of clicks *)
          ignore (Jv.call Jv.global "setTimeout" [| Jv.callback ~arity:1 (fun _ -> pressed d; Jv.undefined) |])
      end);
  listen pages "mousedown" (fun e ->
      match !drag with
      | Some d when d.unit = 1 && Jv.to_int (Jv.get e "button") = 0 ->
        d.unit <- (Jv.to_int (Jv.get e "detail") - 1) mod 3 + 1;
        let x, y = client e in
        (* (the double-click of a link follows it, without selecting) *)
        if d.unit > 1 && Preview.link_at (preview ()) x y <> None then begin
          d.cancelled <- true;
          drag := None;
          ignore (Jv.call e "preventDefault" [||])
        end else if d.unit > 1 then begin
          d.extend <- false;
          ignore (Jv.call e "preventDefault" [||])
        end
      | _ -> ());
  listen pages "pointermove" (fun e ->
      match !drag with
      | Some d when strict (Jv.get e "pointerId") d.id ->
        let x, y = client e in
        if d.moved || Float.hypot (x -. d.x) (y -. d.y) >= 4. then begin
          d.moved <- true;
          caf d.frame;
          d.frame <- raf (fun () ->
              d.seq <- d.seq + 1;
              let seq = d.seq in
              ignore (Fut.map (function
                  | Some head when is_drag d && seq = d.seq && (d.place <> None || d.extend) -> select_to d head
                  | _ -> ())
                  (caret_at ~caret:(d.unit = 1) (point_at x y))))
        end
      | _ -> ());
  let end_drag e =
    match !drag with
    | Some d when strict (Jv.get e "pointerId") d.id ->
      drag := None;
      caf d.frame;
      if not (Js.truthy (Dom.get_prop (el "source") "hidden")) then ignore (Jv.call (editor ()) "focus" [||])
    | _ -> () in
  listen pages "pointerup" end_drag;
  listen pages "pointercancel" end_drag;
  (* On touch screens, a long press *)
  let press = ref None in
  let end_press () = Option.iter (fun (_, _, t) -> ignore (Jv.call Jv.global "clearTimeout" [| t |])) !press; press := None in
  listen ~options:passive pages "touchstart" (fun e ->
      end_press ();
      let touches = Jv.get e "touches" in
      if Jv.to_int (Jv.get touches "length") = 1 then begin
        let x, y = client (Jv.Jarray.get touches 0) in
        let timer = Jv.call Jv.global "setTimeout" [| Jv.callback ~arity:1 (fun _ ->
            press := None;
            if to_source x y then begin
              let vibrate = Jv.get (Jv.get Jv.global "navigator") "vibrate" in
              if not (Jv.is_none vibrate) then ignore (Jv.call (Jv.get Jv.global "navigator") "vibrate" [| Jv.of_int 10 |])
            end;
            Jv.undefined); Jv.of_int 500 |] in
        press := Some (x, y, timer)
      end);
  listen ~options:passive pages "touchmove" (fun e ->
      let touches = Jv.get e "touches" in
      let t = Jv.Jarray.get touches 0 in
      match !press with
      | Some (px, py, _) when Jv.to_int (Jv.get touches "length") <> 1
                              || Float.hypot (num (Jv.get t "clientX") -. px) (num (Jv.get t "clientY") -. py) > 10. -> end_press ()
      | _ -> ());
  listen pages "touchend" (fun _ -> end_press ());
  listen pages "touchcancel" (fun _ -> end_press ());
  listen pages "contextmenu" (fun e ->
      if Js.truthy (Jv.get (Jv.call Jv.global "matchMedia" [| Jv.of_string "(pointer: coarse)" |]) "matches")
      then ignore (Jv.call e "preventDefault" [||])
      else open_preview_menu e);
  (* The keys, when the preview has the focus *)
  List.iter (fun type_ -> listen pages type_ (fun e ->
      let text = if editable () then selected_text () else Jstr.empty in
      if not (Jstr.is_empty text) then begin
        ignore (Jv.call e "preventDefault" [||]);
        ignore (Jv.call (Jv.get e "clipboardData") "setData" [| Jv.of_string "text/plain"; Jv.of_jstr text |]);
        if type_ = "cut" then replace_selection Jstr.empty "delete.cut"
      end)) [ "copy"; "cut" ];
  listen pages "paste" (fun e ->
      if editable () then begin
        ignore (Jv.call e "preventDefault" [||]);
        replace_selection (Jv.to_jstr (Jv.call (Jv.get e "clipboardData") "getData" [| Jv.of_string "text/plain" |])) "input.paste"
      end);
  listen pages "keydown" (fun e ->
      let b k = Js.truthy (Jv.get e k) in
      if (if platform = "mac" then b "metaKey" && not (b "ctrlKey") else b "ctrlKey" && not (b "metaKey")) && not (b "altKey") then begin
        let key = Jstr.to_string (Js.Str.lower (Jv.to_jstr (Jv.get e "key"))) and shift = b "shiftKey" in
        let action = match key with
          | "z" -> Some (if shift then "redo" else "undo")
          | "y" when not shift -> Some "redo"
          | "a" when not shift -> Some "selectAll"
          | _ -> None in
        match action with
        | Some a when editable () -> ignore (Jv.call e "preventDefault" [||]); (List.assoc a editing) ()
        | _ -> ()
      end);
  (* The menu *)
  let menu = Lazy.force preview_menu in
  Dom.set_prop menu "id" (Jv.of_string "preview-menu");
  El.set_at (v "role") (Some (v "menu")) menu;
  Dom.set_prop menu "hidden" Jv.true';
  List.iter (function
      | None -> El.append_children menu [ Dom.el "hr" ]
      | Some (action, label, key) ->
        let b = Dom.el "button" in
        El.set_at (v "role") (Some (v "menuitem")) b;
        Jv.set (Dom.get_prop b "dataset") "action" (Jv.of_string action);
        ignore (Jv.call (El.to_jv b) "append" [| Jv.of_string label |]);
        let kbd = Dom.el "kbd" in
        Dom.set_prop kbd "textContent" (Jv.of_string (mod_ ^ key));
        El.append_children b [ kbd ];
        Dom.on' b Ev.click (fun _ ->
            close_preview_menu ();
            ignore (Jv.call (editor ()) "focus" [||]);
            (List.assoc action editing) ());
        El.append_children menu [ b ])
    [ Some ("cut", "Cut", "X"); Some ("copy", "Copy", "C"); Some ("paste", "Paste", "V"); None;
      Some ("undo", "Undo", "Z"); Some ("redo", "Redo", if platform = "mac" then "⇧Z" else "Y"); None;
      Some ("selectAll", "Select all", "A") ];
  (* (AI assistance, when on: the page under the pointer, the selection) *)
  let hr = Dom.el "hr" in
  Dom.set_prop hr "className" (Jv.of_string "ai-only");
  El.append_children menu [ hr ];
  List.iter (fun (label, question) ->
      let b = Dom.el "button" in
      El.set_at (v "role") (Some (v "menuitem")) b;
      Dom.set_prop b "className" (Jv.of_string "ai-only");
      Jv.set (Dom.get_prop b "dataset") "ai" (Jv.of_string (if String.starts_with ~prefix:"Explain" label then "selection" else "page"));
      ignore (Jv.call (El.to_jv b) "append" [| Jv.of_string label |]);
      Dom.on' b Ev.click (fun _ -> close_preview_menu (); ask_ai (v (question ())));
      El.append_children menu [ b ])
    [ "Check the layout of this page with AI", (fun () ->
          Printf.sprintf "Check the layout of page %d: is anything wrong (overfull lines, overflowing content, bad breaks, misplaced figures)? Say what, and how to fix it." (!menu_page + 1));
      "Explain the selection with AI", (fun () -> "Explain the selected text.") ];
  El.append_children (Document.body G.document) [ menu ];
  listen ~options:Jv.true' (Jv.get Jv.global "document") "pointerdown" (fun e ->
      if not (Js.truthy (Dom.get_prop menu "hidden")) && not (Jv.to_bool (Jv.call (El.to_jv menu) "contains" [| Jv.get e "target" |])) then
        close_preview_menu ());
  listen (El.to_jv menu) "keydown" (fun e ->
      let items = Dom.query_all menu "button:not(:disabled)" in
      let n = List.length items in
      let active = Jv.get (Jv.get Jv.global "document") "activeElement" in
      let rec index i = function [] -> -1 | x :: r -> if strict (El.to_jv x) active then i else index (i + 1) r in
      let i = index 0 items in
      match Jv.to_string (Jv.get e "key") with
      | "Escape" | "Tab" -> ignore (Jv.call e "preventDefault" [||]); close_preview_menu (); ignore (Jv.call (editor ()) "focus" [||])
      | ("ArrowDown" | "ArrowUp") as k ->
        ignore (Jv.call e "preventDefault" [||]);
        let down = k = "ArrowDown" in
        let j = if i < 0 then (if down then 0 else n - 1) else (i + (if down then 1 else n - 1)) mod (max n 1) in
        if j >= 0 && j < n then ignore (Jv.call (El.to_jv (List.nth items j)) "focus" [||])
      | _ -> ());
  List.iter (fun (target, type_) -> listen ~options:passive target type_ (fun _ -> close_preview_menu ()))
    [ Jv.global, "blur"; Jv.global, "resize"; pages, "scroll" ];
  Dom.on' (el "to-preview") Ev.click (fun _ -> ignore (show_in_preview ()); ignore (Jv.call (editor ()) "focus" [||]));
  let zoom = el "zoom" and page_input = el "page-input" in
  listen (El.to_jv zoom) "change" (fun _ ->
      let value = Jv.to_jstr (Dom.get_prop zoom "value") in
      if not (Jstr.equal value (v "custom")) then
        Preview.set_zoom (preview ()) (Preview.mode_of (Jv.of_jstr value)));
  Dom.on' (el "zoom-in") Ev.click (fun _ -> Preview.zoom_step (preview ()) 1.);
  Dom.on' (el "zoom-out") Ev.click (fun _ -> Preview.zoom_step (preview ()) (-1.));
  let current () = (preview ()).current in
  Dom.on' (el "prev-page") Ev.click (fun _ -> Preview.goto (preview ()) (current () - 1));
  Dom.on' (el "next-page") Ev.click (fun _ -> Preview.goto (preview ()) (current () + 1));
  listen (El.to_jv page_input) "keydown" (fun e ->
      if strict (Jv.get e "key") (Jv.of_string "Enter") then begin
        let n = num (Jv.call Jv.global "Number" [| Dom.get_prop page_input "value" |]) -. 1. in
        (* (not a number: the last page, as the comparisons of NaN made it) *)
        Preview.goto (preview ()) (if Float.is_nan n then max_int else int_of_float n);
        ignore (Jv.call (El.to_jv page_input) "blur" [||])
      end);
  listen (El.to_jv page_input) "focus" (fun _ -> ignore (Jv.call (El.to_jv page_input) "select" [||]))

let exports =
  let o = Jv.obj [|
      "setup", Jv.callback ~arity:1 (fun _ -> setup (); Jv.undefined);
      "showInPreview", Jv.callback ~arity:1 (fun _ -> Jv.of_bool (show_in_preview ()));
      "platform", Jv.of_string platform;
      "mod", Jv.of_string mod_;
      "editable", Jv.callback ~arity:1 (fun _ -> Jv.of_bool (editable ()));
      "runKey", Jv.callback ~arity:1 (fun names -> Jv.of_bool (run_key (Jv.to_list Jv.to_string names)));
      "selectedText", Jv.callback ~arity:1 (fun _ -> Jv.of_jstr (selected_text ()));
      "editing", editing_js;
      "showCursor", Jv.callback ~arity:1 (fun _ -> Jv.of_bool (show_cursor ()));
      "markCursor", Jv.callback ~arity:1 (fun o ->
          mark_cursor ~scroll:(not (Jv.is_none o) && Js.truthy (Jv.get o "scroll")) (); Jv.undefined);
    |] in
  Js.property o "cursorMoved" ~get:(fun () -> Jv.of_bool !cursor_moved) ~set:(fun x -> cursor_moved := Js.truthy x; Jv.undefined);
  Js.property o "changesUntaken" ~get:(fun () -> Jv.of_bool !changes_untaken) ~set:(fun x -> changes_untaken := Js.truthy x; Jv.undefined);
  o
