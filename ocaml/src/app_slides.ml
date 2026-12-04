(* (A port of a section of the script of index.html.) *)

open Brr
open App

let slides = ref false
let follow_pending = ref false
(* The slide shown was chosen by the keys since the cursor last moved or
   the text changed, which follow then leaves *)
let paged = ref false

let doc () = Cm.State.doc (Cm.View.state (editor ()))
let doc_text () = Cm.Text.to_string (doc ())
let cursor_line () =
  let s = Cm.View.state (editor ()) in
  (Cm.Text.line_at (Cm.State.doc s) (Cm.Selection.head (Cm.Selection.main (Cm.State.selection s)))).number
let current () = Preview.current (preview ())
let count () = Preview.count (preview ())
let goto page = Preview.goto (preview ()) page
let source_hidden () = El.prop El.Prop.hidden (el "source")

let main_text () =
  match main () with
  | Some main when not (Jstr.is_empty main) ->
    (match file main with
     | None -> Jstr.empty
     | Some data ->
       if (match open_path () with Some p -> Js.Str.equal p main | None -> false) then doc_text ()
       else Project.decode_text data)
  | _ -> Jstr.empty

(* The slide of the cursor, or None: the pages of its frame (the current
   one if it is among them: overlays), else the place of its line *)
let slide_of_cursor () =
  let line = cursor_line () in
  let list = Beamer.frames (doc_text ()) in
  let frame = List.find_opt (fun (f : Beamer.frame) -> line >= f.from && line <= f.to_) list in
  let path = open_path () in
  (* (the slides of a frame are contiguous: those next to the slide nearest) *)
  let pages_showing path l0 l1 = match path with Some p -> App_index.pages_around p l0 l1 | None -> [] in
  let pages_of (f : Beamer.frame) = pages_showing path f.from f.to_ in
  let last l = match List.rev l with x :: _ -> Some x | [] -> None in
  let current = current () in
  let found = match frame with
    | Some frame ->
      let pages = pages_of frame in
      if List.exists (Int.equal current) pages then `Page current
      (* The engine shipping the frame again an overlay at a time (a run
         after an edit), the slide shown later than those shipped yet: it
         stays, rather than go back to the first one meanwhile *)
      else if (match last pages with
          | Some l -> current > l
                      && l = Array.length (viewer ()).doc.pages - 1
                      && not (hooks.output_complete ())
          | None -> false) then `None
      else (match pages with p :: _ -> `Page p | [] -> `Next)
    | None when not (List.is_empty list) ->
      (* Between frames: a slide of the line between those of the frames
         around it (a frame made by a macro: \calloutframe{...}), else the
         last slide of the frame before, if any *)
      let before = last (List.filter (fun (f : Beamer.frame) -> f.to_ < line) list) in
      let after = List.find_opt (fun (f : Beamer.frame) -> f.from > line) list in
      let pages = match before with Some f -> pages_of f | None -> [] in
      let next = match after with Some f -> pages_of f | None -> [] in
      let lo = Option.value ~default:(-1) (last pages) in
      let own = List.filter (fun p -> p > lo && (match next with n :: _ -> p < n | [] -> true)) (pages_showing path line line) in
      (match own with
       | first :: _ -> `Page (if List.exists (Int.equal current) own then current else first)
       | [] -> (match last pages with Some p -> `Page p | None -> `None))
    | None -> `Next in
  match found with
  | `Page p -> Some p
  | `None -> None
  | `Next ->
    if Option.is_some frame then None
    else
      Option.bind path (fun p -> App_index.preview_at p line)

(* Show the slide of the cursor, once it is in the preview *)
let follow () =
  if !paged then follow_pending := false
  else begin
    follow_pending := true;
    if !slides && Option.is_some (open_path ()) && not (source_hidden ()) then
      match slide_of_cursor () with
      | None -> ()
      | Some page ->
        follow_pending := false;
        if page <> current () then goto page
  end

(* The frames of the open file, in the editor bar *)
let frame_list : Beamer.frame list ref = ref []
let update_frames () =
  let select = el "frames" in
  let show = !slides && (match open_path () with
      | Some p -> not (source_hidden ()) && Js.Str.equal (Path.extension p) (v "tex") | None -> false) in
  frame_list := (if show then Beamer.frames (doc_text ()) else []);
  El.set_prop El.Prop.hidden (not show || List.is_empty !frame_list) select;
  El.set_prop El.Prop.hidden (not show) (el "new-frame");
  if not (El.prop El.Prop.hidden select) then begin
    let line = cursor_line () in
    let rec index i = function
      | [] -> -1 | (f : Beamer.frame) :: r -> if line >= f.from && line <= f.to_ then i else index (i + 1) r in
    let current = index 0 !frame_list in
    (* (as new Option(text, value)) *)
    let option ?(at = []) text value = El.option ~at:(At.value value :: at) [ El.txt text ] in
    let options = List.mapi (fun i (f : Beamer.frame) ->
        let title = match f.title with Some t when not (Jstr.is_empty t) -> t | _ -> v "(untitled)" in
        option (Jstr.concat [ v (string_of_int (i + 1)); v ". "; title ]) (v (string_of_int i))) !frame_list in
    let options =
      if current < 0 then option ~at:[ At.disabled ] (v "Frames…") Jstr.empty :: options
      else options in
    El.set_children select options;
    El.set_prop El.Prop.value (v (if current < 0 then "" else string_of_int current)) select
  end

let update_slides () =
  let on = match (Project.meta (project ())).slides with None -> Beamer.is_beamer (main_text ()) | Some s -> s in
  if on <> !slides then begin
    slides := on;
    El.set_at (v "aria-pressed") (Some (v (if on then "true" else "false"))) (el "slides");
    El.set_prop El.Prop.hidden (not on) (el "present");
    let preview = preview () in
    Preview.set_single preview on;
    Preview.set_zoom preview (if on then Fit_page else match (Project.meta (project ())).zoom with
      | None -> Fit_width | Some z -> zoom_mode z);
    update_frames ();
    if on then follow ()
  end

let slide_page move =
  if not !slides || El.inner_h (el "pages") = 0. then false
  else begin
    paged := true;
    goto (Int.max 0 (Int.min (current () + move) (count () - 1)));
    true
  end

let slide_key e =
  let k = Ev.as_type e in
  if not (Ev.Keyboard.ctrl_key k || Ev.Keyboard.alt_key k || Ev.Keyboard.meta_key k) then begin
    let key = Jstr.to_string (Ev.Keyboard.key k) in
    let moves = [ "ArrowDown", 1; "ArrowRight", 1; "PageDown", 1; " ", 1; "ArrowUp", -1; "ArrowLeft", -1; "PageUp", -1 ] in
    let target = match List.find_map (fun (k, m) -> if String.equal k key then Some m else None) moves with
      | Some move -> Some (current () + (if Ev.Keyboard.shift_key k && key = " " then -1 else move))
      | None -> if key = "Home" then Some 0 else if key = "End" then Some (count () - 1) else None in
    Option.iter (fun target ->
        Ev.prevent_default e;
        goto (Int.max 0 (Int.min target (count () - 1)))) target
  end

let scroll_into_view pos = Cm.View.scroll_into_view ~y:"center" pos

(* Slides (one page at a time) or all the pages (the button and the menu) *)
let toggle () =
  Project.set_meta (project ()) [ Slides (not !slides) ];
  update_slides ()

let setup () =
  Dom.on' (el "slides") Ev.click (fun _ -> toggle ());
  Dom.on' (el "present") Ev.click (fun _ ->
      let pages = el "pages" in
      Dom_views.request_fullscreen pages (fun () -> El.set_has_focus true pages));
  (* A click on a slide leaves the focus in the editor (to type at the
     place clicked), whose PageUp/PageDown move between slides (see
     slide_page). Without the editor, or in a window of its own, the preview
     takes the focus: arrows, PageUp/PageDown, Space, Home and End move
     between slides. *)
  Dom.on' (el "pages") Ev.click (fun _ ->
      if !slides then
        if source_hidden () || !preview_detached then Page_dom.focus ~prevent_scroll:true (el "pages")
        else Cm.View.focus (editor ()));
  Dom.on' (el "pages") Ev.keydown (fun e -> if !slides then slide_key e);
  Dom.on' (el "frames") Ev.change (fun _ ->
      let i = Js.number (El.prop El.Prop.value (el "frames")) in
      match List.nth_opt !frame_list (if Float.is_integer i && i >= 0. then int_of_float i else -1) with
      | exception Invalid_argument _ -> ()
      | None -> ()
      | Some frame ->
        let editor = editor () in
        let pos = (Cm.Text.line (doc ()) frame.from).to_ in
        Cm.View.dispatch editor ~anchor:pos ~effects:[ scroll_into_view pos ];
        Cm.View.focus editor;
        send_cursor ();
        follow ());
  Dom.on' (el "new-frame") Ev.click (fun _ ->
      let editor = editor () in
      let doc = doc () in
      let line = cursor_line () in
      let frame = List.find_opt (fun (f : Beamer.frame) -> line >= f.from && line <= f.to_) (Beamer.frames (doc_text ())) in
      let at = (Cm.Text.line doc (match frame with Some f -> f.to_ | None -> line)).to_ in
      let text = "\n\n\\begin{frame}{Title}\n  \n\\end{frame}" in
      let title = at + Js.index_of (v text) (v "Title") in
      Cm.View.dispatch editor ~changes:[ { from = at; to_ = None; insert = v text } ] ~anchor:title ~head:(title + 5)
        ~effects:[ scroll_into_view title ];
      Cm.View.focus editor)
