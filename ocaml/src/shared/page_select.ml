open Brr
module E = Page_editor
module D = Page_dom

type item =
  | Separator of { cls : string option; visible : unit -> bool }
  | Item of { label : string; key : string option; cls : string option;
              enabled : text:bool -> read_only:bool -> bool; visible : unit -> bool;
              run : unit -> unit }

let mod_ = if D.is_mac then "⌘" else "Ctrl+"

let edit_items (editor : E.t) =
  let always () = true in
  let item ?(enabled = fun ~text:_ ~read_only:_ -> true) label key action =
    Item { label; key = Some key; cls = None; enabled; visible = always;
           run = (fun () -> editor.focus (); editor.edit action) } in
  [ item "Cut" "X" E.Cut ~enabled:(fun ~text ~read_only -> text && not read_only);
    item "Copy" "C" E.Copy ~enabled:(fun ~text ~read_only:_ -> text);
    item "Paste" "V" E.Paste ~enabled:(fun ~text:_ ~read_only -> not read_only);
    Separator { cls = None; visible = always };
    item "Undo" "Z" E.Undo; item "Redo" (if D.is_mac then "⇧Z" else "Y") E.Redo;
    Separator { cls = None; visible = always };
    item "Select all" "A" E.Select_all ]

type drag = {
  pointer : D.pointer; x : float; y : float; point : int * float * float;
  mutable by : E.by; mutable moved : bool; mutable extend : bool;
  anchor_path : Jstr.t option;
  mutable place : (Tags.place * Jstr.t) option; mutable seq : int; mutable frame : D.frame;
  mutable pressed : bool; mutable cancelled : bool }

type t = {
  preview : Preview.t; index : Page_index.t; editor : E.t; pages : El.t;
  resolve : Jstr.t -> Jstr.t; shown : Jstr.t -> bool; stale : Jstr.t -> bool; pending : unit -> bool;
  on_mark : (int * string) option -> unit;
  on_stack : (Tags.frame list -> Tags.place option -> float -> float -> unit) option;
  (* where the caret was drawn, or where the pages were clicked last: of
     the places of a text written several times, the caret takes the one
     nearest it *)
  mutable hint : Tags.hint option;
  mutable caret_glyph : Tags.glyph option; (* the glyph of the caret drawn *)
  mutable caret_page : int; (* its page *)
  mutable drag : drag option;
  mutable moved : bool; (* since the pages last scrolled to the mark *)
  mutable request : int;
  mutable budget : int; mutable budget_key : (Jstr.t * int * int) option; (* layouts left for the caret there *)
  mutable hover : float * float; mutable hover_frame : D.frame;
  menu : El.t; mutable menu_items : (El.t * item) list; mutable menu_page : int;
}

let point_at t x y = Preview.point_at t.preview x y
let index t = Page_index.index t.index
let text_of t = Page_index.text_of t.index
let xdv_rect (r : Tags.rect) : Xdv.rect = { x0 = r.x0; x1 = r.x1; y0 = r.y0; y1 = r.y1 }
let pos (p : Tags.place) = { E.line = p.line; column = p.column }

let go_to_source t (index_, x, y) =
  match Page_index.tags_of t.index index_ with
  | None -> ()
  | Some tags ->
    ignore (Fut.map (fun glyphs ->
        match Tags.source_at ~shown:t.shown tags glyphs x y (text_of t) with
        | None -> ()
        | Some found -> t.editor.go_to (t.resolve found.file) (pos found))
        (Page_index.page_glyphs t.index index_))

(* Ctrl-click: the stack of the glyph nearest the point (see Tags.stack) *)
let show_stack t x y =
  match t.on_stack, point_at t x y with
  | Some on_stack, Some (index_, bx, by) ->
    (match Page_index.tags_of t.index index_ with
     | None -> false
     | Some tags ->
       ignore (Fut.map (fun glyphs ->
           Option.iter (fun g ->
               on_stack (Tags.stack tags g (text_of t)) (Tags.place_of_glyph ~shown:t.shown tags g (text_of t)) x y)
             (Tags.nearest glyphs bx by))
           (Page_index.page_glyphs t.index index_));
       true)
  | _ -> false

let to_source t x y =
  match point_at t x y with
  | None -> false
  | Some point -> go_to_source t point; true

(* The place at a point of the pages, and the path of its file in the
   project. With caret, between two characters (as a click places the
   caret), otherwise of the character there *)
let caret_at ?(caret = true) t point : (Tags.place * Jstr.t) option Fut.t =
  match point with
  | Some (page, x, y) ->
    (match Page_index.tags_of t.index page with
     | None -> Fut.return None
     | Some tags ->
       Fut.map (fun glyphs ->
           match Tags.source_at ~caret ~shown:t.shown tags glyphs x y (text_of t) with
           | Some found ->
             t.hint <- Some { page; x; y };
             Some (found, t.resolve found.file)
           | None -> None)
         (Page_index.page_glyphs t.index page))
  | None -> Fut.return None

let is_drag t d = match t.drag with Some x -> x == d | None -> false

(* The selection of a drag, to the place head: from the character, word or
   line of its start (or the anchor of the editor, with Shift) to that of
   head, in the file shown (opened if it is that of the start) *)
let select_to t d ((head, head_path) : Tags.place * Jstr.t) =
  let same_path () = match d.place with Some (_, p) -> Jstr.equal p head_path | None -> false in
  let shown =
    t.editor.is_open head_path
    || (not d.extend && same_path () && (t.editor.open_file head_path; t.editor.is_open head_path)) in
  if shown && (if d.extend then Option.equal Jstr.equal d.anchor_path (Some head_path) else same_path ()) then
    t.editor.select head_path
      (if d.extend then E.Editor else E.Place (pos (fst (Option.get d.place)))) (pos head) d.by

(* The text cursor over the text that clicks place the caret in: a glyph
   with a place in the project, the pointer level with it and less than a
   space away (words of a line make one area). Links keep the hand (an
   inline style of the preview), the rest the arrow *)
let rec over_text t x y =
  match point_at t x y with
  | None -> false
  | Some (page, px, py) ->
    match Page_index.tags_of t.index page with
    | None -> false
    | Some tags ->
      match Page_index.glyphs_now t.index page with
      | None ->
        ignore (Fut.map (fun _ -> let x, y = t.hover in hover_at t x y) (Page_index.page_glyphs t.index page));
        false
      | Some glyphs ->
        let space = 4. and pad = 1. in (* bp *)
        Array.exists (fun (g : Tags.glyph) ->
            py >= g.y0 -. pad && py <= g.y1 +. pad && px >= g.x0 -. space && px <= g.x1 +. space
            && Option.is_some (Tags.place_of_glyph tags g (text_of t)))
          glyphs
and hover_at t x y =
  t.hover <- (x, y);
  D.cancel_frame t.hover_frame;
  t.hover_frame <- D.request_frame (fun () ->
      El.set_class (Jstr.v "over-text") (Option.is_some t.drag || over_text t x y) t.pages)

let pressed t d =
  if not (d.pressed || d.cancelled) then begin
    d.pressed <- true;
    ignore (Fut.map (fun place ->
        (* (a quick click may be over: drag None) *)
        match place with
        | Some place when is_drag t d || Option.is_none t.drag ->
          d.place <- Some place;
          if not d.moved then select_to t d place
        | _ -> ())
        (caret_at ~caret:(d.by = E.Char) t (Some d.point)))
  end

(* ----------------------------------------------------------------
   The mark *)

let unmark t = Preview.mark t.preview None []; t.on_mark None
let cursor_moved t = t.moved <- true
let moved t = t.moved
let scrolled t = t.moved <- false

(* The caret on pages laid out (with their glyphs): by the view of the log
   of each (Page_index.tags_of: the pages of an output before a rollback
   keep theirs); exact on one first *)
let caret_on t pages path (head : E.pos) =
  let groups = List.fold_left (fun groups i ->
      match Page_index.tags_of t.index i, Page_index.page t.index i with
      | Some tags, Some page ->
        (match List.find_opt (fun (tags', _) -> tags' == tags) groups with
         | Some (_, l) -> l := page :: !l; groups
         | None -> groups @ [ tags, ref [ page ] ])
      | _ -> groups) [] pages in
  let exact = function Some (c : Tags.caret) -> c.exact | None -> false in
  List.fold_left (fun found (tags, l) ->
      if exact found then found
      else
        let c = Tags.caret ?hint:t.hint tags (List.rev !l) path head.line head.column (text_of t) in
        if exact c || Option.is_none found then c else found)
    None groups

(* The rectangles of a selection on a page *)
let selection_rects t page path (a : E.pos) (b : E.pos) =
  match Page_index.tags_of t.index page, Page_index.page t.index page with
  | Some tags, Some p -> Tags.range_rects tags p.entries p.glyphs path a.line a.column b.line b.column (text_of t)
  | _ -> []

(* The pages laid out to find the caret, for a cursor move (those laid out
   already are free) *)
let layout_budget = 8

(* The mark with the pages laid out, or the pages it needs *)
let mark_now t scroll =
  t.caret_glyph <- None;
  match index t, t.editor.selection () with
    | None, _ | _, None -> None
    | Some _, Some { path; _ } when t.stale path -> None
    | Some _, Some { path; anchor; head } ->
      let preview = t.preview in
      let count = Preview.count preview in
      let key = (path, head.line, head.column) in
      if not (match t.budget_key with Some (p, l, c) -> Jstr.equal p path && l = head.line && c = head.column | None -> false)
      then (t.budget_key <- Some key; t.budget <- layout_budget);
      let current = Preview.current preview in
      let near = Option.value (Page_index.page_at t.index ~current path head.line) ~default:current in
      (* (the page of the hint first: the text may be there too) *)
      let hint = match t.hint with None -> [] | Some h -> [ h.page ] in
      let order = List.fold_left (fun acc i -> if List.exists (Int.equal i) acc then acc else acc @ [ i ]) [] (hint @ [ near; near - 1; near + 1 ]) in
      let order = List.filter (fun i -> i >= 0 && i < count) order in
      let missing l = List.filter (fun i -> not (Page_index.has_glyphs t.index i)) l in
      let exact = function Some (c : Tags.caret) -> c.exact | None -> false in
      match missing order with
      | _ :: _ as l -> Some l
      | [] ->
        let caret = caret_on t order path head in
        let result =
          if exact caret then `Caret caret
          else
            (* elsewhere: the pages showing the line (or the one before, see
               Tags.caret), outwards from the page near; those laid out, and
               a few more by cursor move *)
            let rec walk seq found need =
              match seq () with
              | Seq.Nil -> if List.is_empty need then `Caret found else `Missing (List.rev need)
              | Seq.Cons (i, rest) ->
                if i >= count || List.exists (Int.equal i) order then walk rest found need
                else if Page_index.has_glyphs t.index i then
                  let c = caret_on t [ i ] path head in
                  if exact c then `Caret c else walk rest (if Option.is_none found then c else found) need
                else if List.length need < t.budget then walk rest found (i :: need)
                else if List.is_empty need then `Caret found
                else `Missing (List.rev need) in
            match walk (Page_index.showing t.index ~from:near path (Int.max 0 (head.line - 1)) head.line) None [] with
            | `Caret c -> `Caret (if Option.is_some c && (Option.is_none caret || exact c) then c else caret)
            | `Missing l -> t.budget <- t.budget - List.length l; `Missing l in
        match result with
        | `Missing l -> Some l
        | `Caret caret ->
          (* While the engine works, the place may not be in the pages yet *)
          if t.pending () && not (exact caret) then None
          else match caret with
            | None -> unmark t; None
            | Some caret ->
              let rects = ref caret.rects and kind = ref "caret" in
              if not (Int.equal anchor.line head.line && Int.equal anchor.column head.column) then begin
                let a, b = if anchor.line < head.line || (anchor.line = head.line && anchor.column < head.column)
                  then anchor, head else head, anchor in
                let selected = selection_rects t caret.page path a b in
                if not (List.is_empty selected) then (rects := selected; kind := "selection")
              end;
              Preview.mark ~scroll:(scroll || t.moved) ~kind:!kind ~focus:(List.map xdv_rect caret.rects)
                preview (Some caret.page) (List.map xdv_rect !rects);
              t.on_mark (Some (caret.page, !kind));
              t.caret_glyph <- caret.g;
              t.caret_page <- caret.page;
              (match caret.rects with
               | c :: _ -> t.hint <- Some { page = caret.page; x = c.x0; y = (c.y0 +. c.y1) /. 2. }
               | [] -> ());
              t.moved <- false;
              None

let mark_fut ?(scroll = false) t =
  t.request <- t.request + 1;
  let request = t.request in
  (* (the pages laid out each time: a bound in case the output changes) *)
  let rec try_ tries =
    if tries >= layout_budget then Fut.return ()
    else match mark_now t scroll with
      | None -> Fut.return ()
      | Some missing ->
        Fut.bind (Fut.of_list (List.map (Page_index.page_glyphs t.index) missing)) (fun _ ->
            if request <> t.request then Fut.return () else try_ (tries + 1)) in
  try_ 0

let mark ?scroll t = ignore (mark_fut ?scroll t)

(* The stack of the glyph of the caret of the editor (Ctrl-click in it) *)
let caret_stack t =
  Fut.map (fun () ->
      match t.caret_glyph, Page_index.tags_of t.index t.caret_page with
      | Some g, Some tags -> Some (Tags.stack tags g (text_of t), Tags.place_of_glyph ~shown:t.shown tags g (text_of t))
      | _ -> None) (mark_fut t)

(* Why the caret is or is not marked, in words (as mark_now decides,
   nothing drawn) *)
let explain t =
  let p = Printf.sprintf in
  let preview = t.preview in
  let common = [
    (* (of the file of the cursor) *)
    p "stale (the engine has not the edits): %b"
      (match t.editor.selection () with Some { path; _ } -> t.stale path | None -> false);
    p "pending (a run): %b" (t.pending ());
    p "mark: %s, %d boxes" (match Preview.mark_index preview with Some i -> p "page %d" (i + 1) | None -> "none")
      (Preview.mark_count preview) ] in
  common @
  match index t, t.editor.selection () with
  | None, _ -> [ "no tags (index)" ]
  | _, None -> [ "no selection (editor)" ]
  | Some _, Some { path; head; _ } ->
    let count = Preview.count preview in
    let near = Page_index.page_at t.index ~current:(Preview.current preview) path head.line in
    let all = List.init count Fun.id in
    let missing = List.filter (fun i -> not (Page_index.has_glyphs t.index i)) all in
    let have = List.filter (fun i -> Page_index.has_glyphs t.index i) all in
    let caret = caret_on t have path head in
    [ p "cursor: %s line %d column %d" (Jstr.to_string path) (head.line + 1) head.column;
      p "pages: %d, near the cursor: %s, hint: %s" count
        (match near with Some i -> p "%d" (i + 1) | None -> "none")
        (match t.hint with Some h -> p "page %d" (h.page + 1) | None -> "none");
      p "pages without glyphs yet: %s" (String.concat " " (List.map (fun i -> string_of_int (i + 1)) missing));
      p "caret in the pages with glyphs: %s" (match caret with
          | None -> "none"
          | Some c -> p "page %d, %s, %d boxes%s" (c.page + 1) (if c.exact then "exact" else "not exact")
                        (List.length c.rects)
                        (match Preview.laid_out preview c.page with
                         | Some true -> "" | Some false -> " (page not laid out)" | None -> " (no such page)")) ]

let show_line t path line =
  match Page_index.page_at t.index ~current:(Preview.current t.preview) path line with
  | None -> false
  | Some page ->
    ignore (Fut.map (fun glyphs ->
        let rects = match Page_index.tags_of t.index page, Page_index.page t.index page with
          | Some tags, Some p -> Tags.range_rects tags p.entries glyphs path line 0 (line + 1) 0 (text_of t)
          | _ -> [] in
        let doc = (Preview.viewer t.preview).doc in
        let w, h = if page < Xdv.page_count doc then let p = Xdv.page doc page in p.size.width, p.size.height else 0., 0. in
        Preview.highlight t.preview page
          (match rects with
           | [] -> [ { Xdv.x0 = 0.; y0 = 0.; x1 = w; y1 = h } ]
           | _ -> List.map xdv_rect rects))
        (Page_index.page_glyphs t.index page));
    true

(* ----------------------------------------------------------------
   The menu *)

let menu_page t = t.menu_page
let close_menu t = El.set_at (Jstr.v "hidden") (Some Jstr.empty) t.menu

(* A right click outside the selection first puts the caret there, as in
   the editor. Over a link, or without a text file, the browser's menu. *)
let open_menu t e =
  let x, y = D.client e in
  if Option.is_some (t.editor.selection ()) && Option.is_none (Preview.link_at t.preview x y) then begin
    D.prevent_default e;
    ignore (Fut.map (fun place ->
        (match place with
         | Some ((place : Tags.place), path) when t.editor.is_open path -> t.editor.place_caret path (pos place)
         | _ -> ());
        let text = not (Jstr.is_empty (t.editor.selected_text ())) and read_only = t.editor.read_only () in
        t.menu_page <- (match point_at t x y with Some (page, _, _) -> page | None -> Preview.current t.preview);
        List.iter (fun (el, item) ->
            match item with
            | Item i ->
              El.set_at (Jstr.v "hidden") (if i.visible () then None else Some Jstr.empty) el;
              El.set_at (Jstr.v "disabled") (if i.enabled ~text ~read_only then None else Some Jstr.empty) el
            | Separator s -> El.set_at (Jstr.v "hidden") (if s.visible () then None else Some Jstr.empty) el)
          t.menu_items;
        El.set_at (Jstr.v "hidden") None t.menu;
        D.place_popup t.menu e x y;
        Option.iter (fun (el, _) -> D.focus ~prevent_scroll:true el)
          (List.find_opt (fun (el, item) -> match item with
               | Item _ -> Option.is_none (El.at (Jstr.v "disabled") el) && Option.is_none (El.at (Jstr.v "hidden") el)
               | Separator _ -> false) t.menu_items))
        (caret_at t (point_at t x y)))
  end

let build_menu t items =
  let menu = t.menu in
  El.set_at (Jstr.v "id") (Some (Jstr.v "preview-menu")) menu;
  El.set_at (Jstr.v "role") (Some (Jstr.v "menu")) menu;
  close_menu t;
  t.menu_items <- List.map (fun item ->
      let el = match item with
        | Separator s ->
          El.hr ~at:(Option.to_list (Option.map (fun c -> At.class' (Jstr.v c)) s.cls)) ()
        | Item i ->
          let b = El.button ~at:(At.v (Jstr.v "role") (Jstr.v "menuitem")
                                 :: Option.to_list (Option.map (fun c -> At.class' (Jstr.v c)) i.cls))
              (El.txt' i.label :: Option.to_list (Option.map (fun k -> El.kbd [ El.txt' (mod_ ^ k) ]) i.key)) in
          ignore (Ev.listen Ev.click (fun _ -> close_menu t; i.run ()) (El.as_target b));
          b in
      el, item) items;
  El.set_children menu (List.map fst t.menu_items);
  El.append_children (Document.body G.document) [ menu ];
  D.on_press_outside menu (fun () -> if Option.is_none (El.at (Jstr.v "hidden") menu) then close_menu t);
  D.on (D.of_el menu) "keydown" (fun e ->
      let buttons = List.filter_map (fun (el, item) -> match item with
          | Item _ when Option.is_none (El.at (Jstr.v "disabled") el) && Option.is_none (El.at (Jstr.v "hidden") el) -> Some el
          | _ -> None) t.menu_items in
      let n = List.length buttons in
      let rec find i = function [] -> -1 | b :: r -> if D.is_focused b then i else find (i + 1) r in
      let i = find 0 buttons in
      match D.key e with
      | "Escape" | "Tab" -> D.prevent_default e; close_menu t; t.editor.focus ()
      | ("ArrowDown" | "ArrowUp") as k when n > 0 ->
        D.prevent_default e;
        let down = k = "ArrowDown" in
        let j = if i < 0 then (if down then 0 else n - 1) else (i + (if down then 1 else n - 1)) mod n in
        D.focus (List.nth buttons j)
      | _ -> ())

(* ----------------------------------------------------------------
   The events of the pages *)

let listen t =
  let pages = D.of_el t.pages in
  let editable () = Option.is_some (t.editor.selection ()) in
  D.on pages "dblclick" (fun e ->
      let x, y = D.client e in
      if Option.is_none (Preview.link_at t.preview x y) then
        if Option.is_some t.drag || Option.is_some (index t) then D.prevent_default e
        else if to_source t x y then D.prevent_default e);
  D.on ~passive:true pages "pointermove" (fun e ->
      if D.kind e <> D.Touch then let x, y = D.client e in hover_at t x y);
  D.on pages "pointerleave" (fun _ ->
      D.cancel_frame t.hover_frame; El.set_class (Jstr.v "over-text") false t.pages);
  D.on pages "pointerdown" (fun e ->
      t.drag <- None;
      let m = D.modifiers e in
      if D.button e = 0 && (m.ctrl || m.meta) && not m.alt && Option.is_some t.on_stack then begin
        let x, y = D.client e in
        (* (not to the document, which would close the menu) *)
        if show_stack t x y then (D.prevent_default e; D.stop_propagation e)
      end else if D.button e = 0 && D.kind e <> D.Touch && not (m.ctrl || m.meta || m.alt) && Option.is_some (index t)
                && not (D.on_scrollbar t.pages e) then begin
        let x, y = D.client e in
        match point_at t x y with
        | None -> ()
        | Some point ->
          let d = { pointer = D.pointer e; x; y; point; by = E.Char; moved = false; extend = m.shift;
                    anchor_path = Option.map (fun (s : E.selection) -> s.path) (t.editor.selection ());
                    place = None; seq = 0; frame = D.no_frame; pressed = false; cancelled = false } in
          t.drag <- Some d;
          D.capture t.pages d.pointer;
          (* the mouse event that follows has the number of clicks *)
          ignore (D.set_timeout 0 (fun () -> pressed t d))
      end);
  D.on pages "mousedown" (fun e ->
      match t.drag with
      | Some d when d.by = E.Char && D.button e = 0 ->
        d.by <- (match (D.detail e - 1) mod 3 with 1 -> E.Word | 2 -> E.Line | _ -> E.Char);
        let x, y = D.client e in
        (* (the double-click of a link follows it, without selecting) *)
        if d.by <> E.Char && Option.is_some (Preview.link_at t.preview x y) then begin
          d.cancelled <- true;
          t.drag <- None;
          D.prevent_default e
        end else if d.by <> E.Char then begin
          d.extend <- false;
          D.prevent_default e
        end
      | _ -> ());
  D.on pages "pointermove" (fun e ->
      match t.drag with
      (* (its release missed: released outside, the focus lost...; or
         moving with no button pressed would select) *)
      | Some d when D.same_pointer (D.pointer e) d.pointer && D.kind e = D.Mouse && D.buttons e land 1 = 0 ->
        t.drag <- None;
        D.cancel_frame d.frame
      | Some d when D.same_pointer (D.pointer e) d.pointer ->
        let x, y = D.client e in
        if d.moved || Float.hypot (x -. d.x) (y -. d.y) >= 4. then begin
          d.moved <- true;
          D.cancel_frame d.frame;
          d.frame <- D.request_frame (fun () ->
              d.seq <- d.seq + 1;
              let seq = d.seq in
              ignore (Fut.map (function
                  | Some head when is_drag t d && seq = d.seq && (Option.is_some d.place || d.extend) -> select_to t d head
                  | _ -> ())
                  (caret_at ~caret:(d.by = E.Char) t (point_at t x y))))
        end
      | _ -> ());
  let end_drag e =
    match t.drag with
    | Some d when D.same_pointer (D.pointer e) d.pointer ->
      t.drag <- None;
      D.cancel_frame d.frame;
      t.editor.focus ()
    | _ -> () in
  D.on pages "pointerup" end_drag;
  D.on pages "pointercancel" end_drag;
  (* On touch screens, a long press *)
  let press = ref None in
  let end_press () = Option.iter (fun (_, _, timer) -> D.clear_timeout timer) !press; press := None in
  D.on ~passive:true pages "touchstart" (fun e ->
      end_press ();
      match D.touches e with
      | [ (x, y) ] ->
        let timer = D.set_timeout 500 (fun () ->
            press := None;
            if to_source t x y then D.vibrate 10) in
        press := Some (x, y, timer)
      | _ -> ());
  D.on ~passive:true pages "touchmove" (fun e ->
      match !press, D.touches e with
      | Some (px, py, _), [ (x, y) ] when Float.hypot (x -. px) (y -. py) <= 10. -> ()
      | Some _, _ -> end_press ()
      | None, _ -> ());
  D.on pages "touchend" (fun _ -> end_press ());
  D.on pages "touchcancel" (fun _ -> end_press ());
  D.on pages "contextmenu" (fun e ->
      (* (on a Mac, Ctrl-click is a right click: the stack, above) *)
      if D.coarse_pointer () || ((D.modifiers e).ctrl && D.button e = 0 && Option.is_some t.on_stack) then D.prevent_default e
      else open_menu t e);
  (* The keys, when the pages have the focus *)
  List.iter (fun (name, cut) -> D.on pages name (fun e ->
      let text = if editable () then t.editor.selected_text () else Jstr.empty in
      if not (Jstr.is_empty text) then begin
        D.prevent_default e;
        D.set_clipboard_text e text;
        if cut then t.editor.replace_selection Jstr.empty `Cut
      end)) [ "copy", false; "cut", true ];
  D.on pages "paste" (fun e ->
      if editable () then begin
        D.prevent_default e;
        t.editor.replace_selection (D.clipboard_text e) `Paste
      end);
  D.on pages "keydown" (fun e ->
      let m = D.modifiers e in
      if (if D.is_mac then m.meta && not m.ctrl else m.ctrl && not m.meta) && not m.alt then begin
        let action = match String.lowercase_ascii (D.key e) with
          | "z" -> Some (if m.shift then E.Redo else E.Undo)
          | "y" when not m.shift -> Some E.Redo
          | "a" when not m.shift -> Some E.Select_all
          | _ -> None in
        match action with
        | Some a when editable () -> D.prevent_default e; t.editor.edit a
        | _ -> ()
      end);
  List.iter (fun (target, name) -> D.on ~passive:true target name (fun _ -> close_menu t))
    [ D.window, "blur"; D.window, "resize"; pages, "scroll" ]

let create ~preview ~index ~editor ~pages ~resolve ?(shown = fun _ -> true) ~stale ~pending ~menu ?(on_mark = ignore) ?on_stack () =
  let t = { preview; index; editor; pages; resolve; shown; stale; pending; on_mark; on_stack; caret_glyph = None; hint = None; drag = None; moved = false;
            request = 0; budget = layout_budget; budget_key = None; caret_page = 0; hover = (0., 0.); hover_frame = D.no_frame;
            menu = El.div []; menu_items = []; menu_page = 0 } in
  build_menu t menu;
  listen t;
  t
