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

let tags = ref Jv.null
let tags_version = ref Jstr.empty
let strict = Jv.strict_equal
let doc_ () = get "document"
let raf f = Jv.call Jv.global "requestAnimationFrame" [| Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined) |]
let caf id = ignore (Jv.call Jv.global "cancelAnimationFrame" [| id |])
let preview () = get "preview"
let viewer () = get "viewer"
let open_path () = get "openPath"
let then_ p f = Jv.call p "then" [| Jv.callback ~arity:1 f |]
let num x = Jv.to_float x
let new_map () = Jv.new' (Jv.get Jv.global "Map") [||]

(* The index, or null without the clock *)
let tag_index () =
  let version x = str (Jv.get (get x) "version") in
  let version = Jstr.concat ~sep:(v " ") [ version "clockOut"; version "filesOut"; version "callsOut" ] in
  if not (Jstr.equal version !tags_version) then begin
    tags_version := version;
    ignore (Jv.call !tags "update" [| Jv.get (get "clockOut") "data"; Jv.get (get "filesOut") "data"; Jv.get (get "callsOut") "data" |])
  end;
  if Js.truthy (Jv.get !tags "empty") then Jv.null else !tags

(* The bytes of a file of the project as the engine read them (the text
   last sent) *)
let sent_bytes = new_map () (* path → { source, bytes } *)
let text_of path =
  if not (Jv.to_bool (Jv.call (files ()) "has" [| path |])) then Jv.null
  else
    let sent = Jv.call (get "sentTexts") "get" [| path |] in
    let doc = if Jv.is_none sent then Jv.undefined else Jv.get sent "doc" in
    let source = if Jv.is_none doc then Jv.call (files ()) "get" [| path |] else doc in
    let cached = Jv.call sent_bytes "get" [| path |] in
    if not (Jv.is_none cached) && strict (Jv.get cached "source") source then Jv.get cached "bytes"
    else begin
      let bytes =
        if Jv.instanceof source ~cons:(Jv.get Jv.global "Uint8Array") then source
        else Tarray.to_jv (Js.encode (if Jv.typeof source = v "string" then Jv.to_jstr source
                                      else Jv.to_jstr (Jv.call source "toString" [||]))) in
      ignore (Jv.call sent_bytes "set" [| path; Jv.obj [| "source", source; "bytes", bytes |] |]);
      bytes
    end
let text_of_js = Jv.callback ~arity:1 text_of

(* The tagged glyphs of a page (xdv.ml), for the pages drawn: page_glyphs
   lays the page out, glyphs_now has the pages laid out (or drawn,
   drawn_glyphs) for the output shown *)
let glyph_bytes = ref Jv.null
let glyph_cache = new_map () and glyphs_now = new_map ()
let current_glyphs () =
  let bytes = Jv.get (viewer ()) "bytes" in
  if not (strict bytes !glyph_bytes) then begin
    glyph_bytes := bytes;
    ignore (Jv.call glyph_cache "clear" [||]);
    ignore (Jv.call glyphs_now "clear" [||])
  end
let page_glyphs index =
  current_glyphs ();
  let key = Jv.of_int index in
  if not (Jv.to_bool (Jv.call glyph_cache "has" [| key |])) then begin
    let bytes = !glyph_bytes in
    let laid = Jv.call (Jv.call (viewer ()) "layout" [| key |]) "then" [|
        Jv.callback ~arity:1 (fun page -> let t = Jv.get page "tagged" in if Jv.is_none t then Jv.of_list Fun.id [] else t);
        Jv.callback ~arity:1 (fun _ -> Jv.of_list Fun.id []) |] in
    ignore (Jv.call glyph_cache "set" [| key; then_ laid (fun glyphs ->
        if strict !glyph_bytes bytes then ignore (Jv.call glyphs_now "set" [| key; glyphs |]);
        glyphs) |])
  end;
  Jv.call glyph_cache "get" [| key |]
let drawn_glyphs index page =
  current_glyphs ();
  let t = Jv.get page "tagged" in
  let glyphs = if Jv.is_none t then Jv.of_list Fun.id [] else t in
  ignore (Jv.call glyphs_now "set" [| index; glyphs |]);
  ignore (Jv.call glyph_cache "set" [| index; Jv.call (Jv.get Jv.global "Promise") "resolve" [| glyphs |] |])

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

let go_to_source point =
  let index = tag_index () in
  if not (Jv.is_null index) then
    ignore (then_ (page_glyphs (Jv.to_int (Jv.get point "index"))) (fun glyphs ->
        let found = Jv.call index "sourceAt" [| glyphs; Jv.get point "x"; Jv.get point "y"; text_of_js |] in
        if Js.truthy found then begin
          let path = project_file (Jv.to_jstr (Jv.get found "file")) in
          let line = Jv.to_int (Jv.get found "line") in
          open_file ~line path;
          if strict (open_path ()) (Jv.of_jstr path) then begin
            let pos = pos_of (editor_doc ()) line (Jv.to_int (Jv.get found "column")) in
            ignore (Jv.call (editor ()) "dispatch" [| Jv.obj [|
                "selection", Jv.obj [| "anchor", Jv.of_int pos |];
                "effects", Jv.call (Cm.get "EditorView") "scrollIntoView" [| Jv.of_int pos; Jv.obj [| "y", Jv.of_string "center" |] |] |] |])
          end;
          reveal "edit"
        end;
        Jv.undefined))

let to_source x y =
  let point = Jv.call (preview ()) "pointAt" [| x; y |] in
  if not (Js.truthy point) then false else (go_to_source point; true)

(* Where the caret was drawn, or where the preview was clicked last: of
   the places of a text written several times, the caret takes the one
   nearest it ({ page, x, y } in bp) *)
let caret_hint = ref Jv.null

(* The place at a point of the preview: { file, line, column, path }. With
   caret, between two characters (as a click places the caret), otherwise
   of the character there (a promise) *)
let caret_at ?(caret = true) point : Jv.t Fut.t =
  let index = tag_index () in
  if not (Js.truthy point) || Jv.is_null index then Fut.return Jv.false'
  else
    Fut.map (function
        | Error _ -> Jv.false'
        | Ok glyphs ->
          let found = Jv.call index "sourceAt" [| glyphs; Jv.get point "x"; Jv.get point "y"; text_of_js;
                                                  Jv.obj [| "caret", Jv.of_bool caret |] |] in
          if Js.truthy found then begin
            caret_hint := Jv.obj [| "page", Jv.get point "index"; "x", Jv.get point "x"; "y", Jv.get point "y" |];
            Js.merge found (Jv.obj [| "path", Jv.of_jstr (project_file (Jv.to_jstr (Jv.get found "file"))) |])
          end else found)
      (Sync.await_js (page_glyphs (Jv.to_int (Jv.get point "index"))))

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
let range_of place unit =
  let state = Jv.get (editor ()) "state" in
  let doc = Jv.get state "doc" in
  let pos = pos_of doc (Jv.to_int (Jv.get place "line")) (Jv.to_int (Jv.get place "column")) in
  if unit = 2 then group_at state pos
  else if unit = 3 then
    let line = Jv.call doc "lineAt" [| Jv.of_int pos |] in
    Jv.to_int (Jv.get line "from"), min (Jv.to_int (Jv.get line "to") + 1) (Jv.to_int (Jv.get doc "length"))
  else pos, pos

type drag = {
  id : Jv.t; x : float; y : float; point : Jv.t;
  mutable unit : int; mutable moved : bool; mutable extend : bool;
  anchor_path : Jv.t; anchor_pos : int;
  mutable place : Jv.t; mutable seq : int; mutable frame : Jv.t;
  mutable pressed : bool; mutable cancelled : bool }
let drag : drag option ref = ref None
let is_drag d = match !drag with Some x -> x == d | None -> false

(* The selection of a drag, to the place head: from the range of its start
   (or the anchor of the editor, with Shift) to that of head *)
let select_to d head =
  let head_path = Jv.get head "path" in
  let place_path () = if Js.truthy d.place then Jv.get d.place "path" else Jv.undefined in
  let go =
    if not (strict head_path (open_path ())) then begin
      if d.extend || not (strict head_path (place_path ())) then false
      else begin
        ignore (call "openFile" [| head_path |]);
        strict (open_path ()) head_path
      end
    end else true in
  if go && (if d.extend then strict d.anchor_path head_path else strict (place_path ()) head_path) then begin
    let from = if d.extend then d.anchor_pos, d.anchor_pos else range_of d.place d.unit in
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
let hover_x = ref Jv.undefined and hover_y = ref Jv.undefined and hover_frame = ref (Jv.of_int 0)
let rec over_text x y =
  let index = tag_index () in
  let point = if Jv.is_null index then Jv.null else Jv.call (preview ()) "pointAt" [| x; y |] in
  if not (Js.truthy point) then false
  else begin
    current_glyphs ();
    let glyphs = Jv.call glyphs_now "get" [| Jv.get point "index" |] in
    if Jv.is_none glyphs then begin
      ignore (then_ (page_glyphs (Jv.to_int (Jv.get point "index"))) (fun _ -> hover_at !hover_x !hover_y; Jv.undefined));
      false
    end else
      let px = num (Jv.get point "x") and py = num (Jv.get point "y") and space = 4. and pad = 1. in (* bp *)
      List.exists (fun g ->
          py >= num (Jv.get g "y0") -. pad && py <= num (Jv.get g "y1") +. pad
          && px >= num (Jv.get g "x0") -. space && px <= num (Jv.get g "x1") +. space
          && Js.truthy (Jv.call index "placeOfGlyph" [| g; text_of_js |]))
        (Jv.to_list Fun.id glyphs)
  end
and hover_at x y =
  hover_x := x; hover_y := y;
  caf !hover_frame;
  hover_frame := raf (fun () -> El.set_class (v "over-text") (!drag <> None || over_text x y) (el "pages"))

let pressed d =
  if not (d.pressed || d.cancelled) then begin
    d.pressed <- true;
    ignore (Fut.map (fun place ->
        (* (a quick click may be over: drag null) *)
        if not ((not (is_drag d) && !drag <> None) || not (Js.truthy place)) then begin
          d.place <- place;
          if not d.moved then select_to d place
        end)
        (caret_at ~caret:(d.unit = 1) d.point))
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

(* The pages showing lines line0 to line1 of a file (by the tags) *)
let pages_showing path line0 line1 =
  let index = tag_index () in
  if Jv.is_null index then []
  else Jv.to_list Jv.to_int (Jv.call index "pagesOf" [| Jv.get (Jv.get (viewer ()) "doc") "pages"; path; Jv.of_int line0; Jv.of_int line1; text_of_js |])
(* The page of a line of a file nearest to the page shown, or None *)
let preview_at path line =
  match pages_showing path line line with
  | [] -> None
  | first :: rest ->
    let current = max 0 (Jv.to_int (Jv.get (preview ()) "current")) in
    Some (List.fold_left (fun a b -> if abs (b - current) < abs (a - current) then b else a) first rest)

let show_in_preview () =
  let path = open_path () in
  if not (Js.truthy path) || Js.truthy (Dom.get_prop (el "source") "hidden") then false
  else begin
    reveal "pdf";
    let slide = if !App_slides.slides then App_slides.slide_of_cursor () else None in
    match slide with
    | Some page -> ignore (Jv.call (preview ()) "goto" [| Jv.of_int page |]); true
    | None ->
      let state = Jv.get (editor ()) "state" in
      let line = Jv.to_int (Jv.get (Jv.call (Jv.get state "doc") "lineAt" [| Jv.get (Jv.get (Jv.get state "selection") "main") "head" |]) "number") in
      match preview_at path line with
      | None -> notify (Jstr.concat [ str path; v (Printf.sprintf ":%d is not in the preview" line) ]); false
      | Some page ->
        (* the glyphs of the line, or the page *)
        ignore (then_ (page_glyphs page) (fun glyphs ->
            let rects = Jv.call !tags "rangeRects" [| glyphs; path; Jv.of_int line; Jv.of_int 0; Jv.of_int (line + 1); Jv.of_int 0; text_of_js |] in
            let p = Jv.Jarray.get (Jv.get (Jv.get (viewer ()) "doc") "pages") page in
            let size = if Jv.is_none p then Jv.undefined else Jv.get p "size" in
            let w, h = if Jv.is_none size then Jv.of_int 0, Jv.of_int 0 else Jv.get size "width", Jv.get size "height" in
            ignore (Jv.call (preview ()) "highlight" [| Jv.of_int page;
                                                       if Jv.to_int (Jv.get rects "length") > 0 then rects
                                                       else Jv.of_list Fun.id [ Jv.obj [| "x0", Jv.of_int 0; "y0", Jv.of_int 0; "x1", w; "y1", h |] ] |]);
            Jv.undefined));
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
  (Jv.is_none c || Js.truthy c) && not (Jv.is_null (tag_index ()))

(* Until the engine has the changes of the text (rolled back for them),
   the tags are those of the text before: the mark stays *)
let changes_untaken = ref false (* changes sent, the engine not rolled back for them *)

(* The mark with the pages laid out, or the pages it needs *)
let mark_tags_now scroll =
  if not (Js.truthy (get "busy")) then changes_untaken := false;
  if Js.truthy (get "debounce") || Js.truthy (get "dirty") || Jv.to_int (Jv.get (get "edited") "size") > 0 || !changes_untaken then None
  else begin
    current_glyphs ();
    let state = Jv.get (editor ()) "state" in
    let doc = Jv.get state "doc" and main = Jv.get (Jv.get state "selection") "main" in
    let head = Jv.to_int (Jv.get main "head") and anchor = Jv.to_int (Jv.get main "anchor") in
    let line, column = place_of doc head and path = open_path () in
    let preview = preview () in
    let count = Jv.to_int (Jv.get preview "count") in
    let near = match preview_at path line with Some p -> p | None -> Jv.to_int (Jv.get preview "current") in
    (* (the page of the hint first: the text may be there too) *)
    let hint = if Jv.is_none !caret_hint then [] else [ Jv.to_int (Jv.get !caret_hint "page") ] in
    let order = List.fold_left (fun acc i -> if List.mem i acc then acc else acc @ [ i ]) [] (hint @ [ near; near - 1; near + 1 ]) in
    let order = List.filter (fun i -> i >= 0 && i < count) order in
    let missing l = List.filter (fun i -> not (Jv.to_bool (Jv.call glyphs_now "has" [| Jv.of_int i |]))) l in
    let pages_of l = Jv.of_list (fun i -> Jv.obj [| "index", Jv.of_int i; "glyphs", Jv.call glyphs_now "get" [| Jv.of_int i |] |]) l in
    let caret_of l = Jv.call !tags "caret" [| pages_of l; path; Jv.of_int line; Jv.of_int column; text_of_js; !caret_hint |] in
    let exact c = Js.truthy c && Js.truthy (Jv.get c "exact") in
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
            `Caret (if Js.truthy all && (not (Js.truthy caret) || exact all) then all else caret) in
      match result with
      | `Missing l -> Some l
      | `Caret caret ->
        (* While the engine works, the place may not be in the pages yet *)
        if (Js.truthy (get "busy") || Js.truthy (get "dirty") || Js.truthy (get "debounce")) && not (exact caret) then None
        else if not (Js.truthy caret) then (ignore (Jv.call preview "mark" [| Jv.null |]); None)
        else begin
          let rects = ref (Jv.get caret "rects") and kind = ref "caret" in
          if anchor <> head then begin
            let l0, c0 = place_of doc (min anchor head) and l1, c1 = place_of doc (max anchor head) in
            let selected = Jv.call !tags "rangeRects" [| Jv.call glyphs_now "get" [| Jv.get caret "page" |]; path;
                                                         Jv.of_int l0; Jv.of_int c0; Jv.of_int l1; Jv.of_int c1; text_of_js |] in
            if Jv.to_int (Jv.get selected "length") > 0 then (rects := selected; kind := "selection")
          end;
          ignore (Jv.call preview "mark" [| Jv.get caret "page"; !rects;
                                            Jv.obj [| "scroll", Jv.of_bool (scroll || !cursor_moved); "kind", Jv.of_string !kind;
                                                      "focus", Jv.get caret "rects" |] |]);
          let c = Jv.Jarray.get (Jv.get caret "rects") 0 in
          caret_hint := Jv.obj [| "page", Jv.get caret "page"; "x", Jv.get c "x0";
                                  "y", Jv.of_float ((num (Jv.get c "y0") +. num (Jv.get c "y1")) /. 2.) |];
          cursor_moved := false;
          None
        end
    end
  end

(* The mark with the tags: the caret, or the selection on the page of its
   head. The pages showing its line are searched first. It is placed at
   once when these pages are laid out (glyphs_now), in particular from
   onDraw: with the page drawn, on the same frame. *)
let mark_tags scroll request : unit Fut.t =
  (* pages laid out each time: a bound in case the output changes *)
  let rec try_ tries =
    if tries >= 4 then Fut.return ()
    else match mark_tags_now scroll with
      | None -> Fut.return ()
      | Some missing ->
        Fut.bind (Sync.await_js (Jv.call (Jv.get Jv.global "Promise") "all" [| Jv.of_list page_glyphs missing |])) (fun _ ->
            if request <> !mark_request then Fut.return () else try_ (tries + 1)) in
  try_ 0

let mark_cursor ?(scroll = false) () =
  incr mark_request;
  (* (the preview follows the cursor: no need to show its line) *)
  Dom.set_prop (el "to-preview") "hidden" (Jv.of_bool (show_cursor ()));
  if not (show_cursor ()) || not (Js.truthy (open_path ())) || Js.truthy (Dom.get_prop (el "source") "hidden") then
    Jv.call (preview ()) "mark" [| Jv.null |]
  else
    (* the edits shown before the engine has them: the caret in them *)
    let overlay = get "overlay" in
    if not (Jv.is_none overlay) && Js.truthy (Jv.call overlay "moveCaret" [||]) then Jv.undefined
    else Fut.to_promise ~ok:(fun () -> Jv.undefined) (Fut.map (fun () -> Ok ()) (mark_tags scroll !mark_request))

let listen ?options target name f =
  ignore (Jv.call target "addEventListener"
            (Array.append [| Jv.of_string name; Jv.callback ~arity:1 (fun e -> f e; Jv.undefined) |]
               (match options with Some o -> [| o |] | None -> [||])))
let passive = Jv.obj [| "passive", Jv.true' |]
let client e = Jv.get e "clientX", Jv.get e "clientY"

(* The menu of the preview *)
let preview_menu = lazy (Dom.el "div")
let menu_page = ref 0
let close_preview_menu () = Dom.set_prop (Lazy.force preview_menu) "hidden" Jv.true'

(* A right click outside the selection first puts the caret there, as in
   the editor. Over a link, or without a text file, the browser's menu. *)
let open_preview_menu e =
  let x, y = client e in
  let preview = preview () in
  if editable () && not (Js.truthy (Jv.call preview "linkAt" [| x; y |])) then begin
    ignore (Jv.call e "preventDefault" [||]);
    ignore (Fut.map (fun place ->
        let ed = editor () in
        if Js.truthy place && strict (Jv.get place "path") (open_path ()) then begin
          let state = Jv.get ed "state" in
          let pos = pos_of (Jv.get state "doc") (Jv.to_int (Jv.get place "line")) (Jv.to_int (Jv.get place "column")) in
          if not (List.exists (fun r -> not (Js.truthy (Jv.get r "empty")) && Jv.to_int (Jv.get r "from") <= pos && pos <= Jv.to_int (Jv.get r "to"))
                    (Jv.to_list Fun.id (Jv.get (Jv.get state "selection") "ranges"))) then
            ignore (Jv.call ed "dispatch" [| Jv.obj [| "selection", Jv.obj [| "anchor", Jv.of_int pos |];
                                                       "scrollIntoView", Jv.true'; "userEvent", Jv.of_string "select.preview" |] |])
        end;
        let text = not (Jstr.is_empty (selected_text ())) and read_only = Js.truthy (Jv.get (Jv.get ed "state") "readOnly") in
        let point = Jv.call preview "pointAt" [| x; y |] in
        menu_page := Jv.to_int (if Js.truthy point && not (Jv.is_none (Jv.get point "index")) then Jv.get point "index" else Jv.get preview "current");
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
        let cx = num x and cy = num y in
        let px f = Jv.of_jstr (Jstr.append (str (Jv.of_float f)) (v "px")) in
        let style = Jv.get (El.to_jv menu) "style" in
        Jv.set style "left" (px (Float.max 4. (Float.min cx (iw -. w -. 4.))));
        Jv.set style "top" (px (Float.max 4. (if cy +. h +. 4. > ih then cy -. h else cy)));
        Option.iter (fun b -> ignore (Jv.call (El.to_jv b) "focus" [| Jv.obj [| "preventScroll", Jv.true' |] |]))
          (Dom.query menu "button:not(:disabled)"))
        (caret_at (Jv.call preview "pointAt" [| x; y |])))
  end

let setup () =
  tags := Jv.new' (Jv.get Tags.exports "Tags") [|
      Jv.callback ~arity:1 (fun name ->
          Jv.of_jstr (project_file (Js.replace (Js.re {|^(?:\.\/+)+|}) ~by:"" (Jv.to_jstr name))));
      get "sentEdits" |];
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
      if not (Js.truthy (Jv.call (preview ()) "linkAt" [| x; y |])) then
        if !drag <> None || not (Jv.is_null (tag_index ())) then ignore (Jv.call e "preventDefault" [||])
        else if to_source x y then ignore (Jv.call e "preventDefault" [||]));
  listen ~options:passive pages "pointermove" (fun e ->
      if not (strict (Jv.get e "pointerType") (Jv.of_string "touch")) then let x, y = client e in hover_at x y);
  listen pages "pointerleave" (fun _ -> caf !hover_frame; El.set_class (v "over-text") false (el "pages"));
  listen pages "pointerdown" (fun e ->
      drag := None;
      let b k = Js.truthy (Jv.get e k) in
      if Jv.to_int (Jv.get e "button") = 0 && not (strict (Jv.get e "pointerType") (Jv.of_string "touch"))
         && not (b "ctrlKey" || b "metaKey" || b "altKey") && not (Jv.is_null (tag_index ())) then begin
        let x, y = client e in
        let point = Jv.call (preview ()) "pointAt" [| x; y |] in
        if Js.truthy point then begin
          let d = { id = Jv.get e "pointerId"; x = num x; y = num y; point; unit = 1; moved = false; extend = b "shiftKey";
                    anchor_path = open_path ();
                    anchor_pos = Jv.to_int (Jv.get (Jv.get (Jv.get (Jv.get (editor ()) "state") "selection") "main") "anchor");
                    place = Jv.null; seq = 0; frame = Jv.of_int 0; pressed = false; cancelled = false } in
          drag := Some d;
          ignore (Jv.call pages "setPointerCapture" [| Jv.get e "pointerId" |]);
          (* the mouse event that follows has the number of clicks *)
          ignore (Jv.call Jv.global "setTimeout" [| Jv.callback ~arity:1 (fun _ -> pressed d; Jv.undefined) |])
        end
      end);
  listen pages "mousedown" (fun e ->
      match !drag with
      | Some d when d.unit = 1 && Jv.to_int (Jv.get e "button") = 0 ->
        d.unit <- (Jv.to_int (Jv.get e "detail") - 1) mod 3 + 1;
        let x, y = client e in
        (* (the double-click of a link follows it, without selecting) *)
        if d.unit > 1 && Js.truthy (Jv.call (preview ()) "linkAt" [| x; y |]) then begin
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
        if d.moved || Float.hypot (num x -. d.x) (num y -. d.y) >= 4. then begin
          d.moved <- true;
          caf d.frame;
          d.frame <- raf (fun () ->
              d.seq <- d.seq + 1;
              let seq = d.seq in
              ignore (Fut.map (fun head ->
                  if is_drag d && seq = d.seq && Js.truthy head && (Js.truthy d.place || d.extend) then select_to d head)
                  (caret_at ~caret:(d.unit = 1) (Jv.call (preview ()) "pointAt" [| x; y |]))))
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
        press := Some (num x, num y, timer)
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
        ignore (Jv.call (preview ()) "setZoom" [| if Jstr.starts_with ~prefix:(v "fit") value then Jv.of_jstr value
                                                  else Jv.call Jv.global "Number" [| Jv.of_jstr value |] |]));
  Dom.on' (el "zoom-in") Ev.click (fun _ -> ignore (Jv.call (preview ()) "zoomStep" [| Jv.of_int 1 |]));
  Dom.on' (el "zoom-out") Ev.click (fun _ -> ignore (Jv.call (preview ()) "zoomStep" [| Jv.of_int (-1) |]));
  let current () = Jv.to_int (Jv.get (preview ()) "current") in
  Dom.on' (el "prev-page") Ev.click (fun _ -> ignore (Jv.call (preview ()) "goto" [| Jv.of_int (current () - 1) |]));
  Dom.on' (el "next-page") Ev.click (fun _ -> ignore (Jv.call (preview ()) "goto" [| Jv.of_int (current () + 1) |]));
  listen (El.to_jv page_input) "keydown" (fun e ->
      if strict (Jv.get e "key") (Jv.of_string "Enter") then begin
        ignore (Jv.call (preview ()) "goto" [| Jv.of_float (num (Jv.call Jv.global "Number" [| Dom.get_prop page_input "value" |]) -. 1.) |]);
        ignore (Jv.call (El.to_jv page_input) "blur" [||])
      end);
  listen (El.to_jv page_input) "focus" (fun _ -> ignore (Jv.call (El.to_jv page_input) "select" [||]))

let exports =
  let o = Jv.obj [|
      "setup", Jv.callback ~arity:1 (fun _ -> setup (); Jv.undefined);
      "tags", Jv.callback ~arity:1 (fun _ -> !tags);
      "tagIndex", Jv.callback ~arity:1 (fun _ -> tag_index ());
      "textOf", text_of_js;
      "pageGlyphs", Jv.callback ~arity:1 (fun i -> page_glyphs (Jv.to_int i));
      "drawnGlyphs", Jv.callback ~arity:2 drawn_glyphs;
      "goToSource", Jv.callback ~arity:1 (fun point -> go_to_source point; Jv.undefined);
      "pagesShowing", Jv.callback ~arity:3 (fun path l0 l1 -> Jv.of_list Jv.of_int (pages_showing path (Jv.to_int l0) (Jv.to_int l1)));
      "previewAt", Jv.callback ~arity:2 (fun path line -> Js.nullable Jv.of_int (preview_at path (Jv.to_int line)));
      "showInPreview", Jv.callback ~arity:1 (fun _ -> Jv.of_bool (show_in_preview ()));
      "platform", Jv.of_string platform;
      "mod", Jv.of_string mod_;
      "editable", Jv.callback ~arity:1 (fun _ -> Jv.of_bool (editable ()));
      "runKey", Jv.callback ~arity:1 (fun names -> Jv.of_bool (run_key (Jv.to_list Jv.to_string names)));
      "selectedText", Jv.callback ~arity:1 (fun _ -> Jv.of_jstr (selected_text ()));
      "editing", editing_js;
      "showCursor", Jv.callback ~arity:1 (fun _ -> Jv.of_bool (show_cursor ()));
      "markCursor", Jv.callback ~arity:1 (fun o ->
          mark_cursor ~scroll:(not (Jv.is_none o) && Js.truthy (Jv.get o "scroll")) ());
    |] in
  Js.property o "cursorMoved" ~get:(fun () -> Jv.of_bool !cursor_moved) ~set:(fun x -> cursor_moved := Js.truthy x; Jv.undefined);
  Js.property o "changesUntaken" ~get:(fun () -> Jv.of_bool !changes_untaken) ~set:(fun x -> changes_untaken := Js.truthy x; Jv.undefined);
  o
