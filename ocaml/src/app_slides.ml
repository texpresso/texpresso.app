(* Slides (beamer): the preview shows one slide at a time, the one of the
   frame being edited. On by default for beamer documents.

   (A port of a section of the script of index.html.) *)

open Brr
open App

let slides = ref false
let follow_pending = ref false
(* The slide shown was chosen by the keys since the cursor last moved or
   the text changed, which follow then leaves *)
let paged = ref false

let state () = Jv.get (editor ()) "state"
let doc_text () = Jv.to_jstr (Jv.call (Jv.get (state ()) "doc") "toString" [||])
let cursor_line () =
  let s = state () in
  Jv.to_int (Jv.get (Jv.call (Jv.get s "doc") "lineAt" [| Jv.get (Jv.get (Jv.get s "selection") "main") "head" |]) "number")
let current () = Jv.to_int (Jv.get (preview ()) "current")
let count () = Jv.to_int (Jv.get (preview ()) "count")
let goto page = ignore (Jv.call (preview ()) "goto" [| Jv.of_int page |])
let source_hidden () = Js.truthy (Dom.get_prop (el "source") "hidden")
let meta () = Jv.get (project ()) "meta"

let main_text () =
  let main = Jv.get (project ()) "main" in
  if Js.truthy main && has_file (Jv.to_jstr main) then
    if (match open_path () with Some p -> Jv.strict_equal (Jv.of_jstr p) main | None -> false) then doc_text ()
    else Project.decode_text (Tarray.of_jv (file (Jv.to_jstr main)))
  else Jstr.empty

(* The slide of the cursor, or None: the pages of its frame (the current
   one if it is among them: overlays), else the place of its line *)
let slide_of_cursor () =
  let line = cursor_line () in
  let list = Beamer.frames (doc_text ()) in
  let frame = List.find_opt (fun (f : Beamer.frame) -> line >= f.from && line <= f.to_) list in
  let path = open_path () in
  let pages_of (f : Beamer.frame) = pages_showing path f.from f.to_ in
  let last l = match List.rev l with x :: _ -> Some x | [] -> None in
  let current = current () in
  let found = match frame with
    | Some frame ->
      let pages = pages_of frame in
      if List.mem current pages then `Page current
      (* The engine shipping the frame again an overlay at a time (a run
         after an edit), the slide shown later than those shipped yet: it
         stays, rather than go back to the first one meanwhile *)
      else if (match last pages with
          | Some l -> current > l
                      && l = Jv.to_int (Jv.get (Jv.get (Jv.get (viewer ()) "doc") "pages") "length") - 1
                      && not (Js.truthy (call "outputComplete" [||]))
          | None -> false) then `None
      else (match pages with p :: _ -> `Page p | [] -> `Next)
    | None when list <> [] ->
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
       | first :: _ -> `Page (if List.mem current own then current else first)
       | [] -> (match last pages with Some p -> `Page p | None -> `None))
    | None -> `Next in
  match found with
  | `Page p -> Some p
  | `None -> None
  | `Next ->
    if frame <> None then None
    else
      let p = call "previewAt" [| Js.nullable Jv.of_jstr path; Jv.of_int line |] in
      if Jv.is_none p then None else Some (Jv.to_int p)

(* Show the slide of the cursor, once it is in the preview *)
let follow () =
  if !paged then follow_pending := false
  else begin
    follow_pending := true;
    if !slides && open_path () <> None && not (source_hidden ()) then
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
      | Some p -> not (source_hidden ()) && Jstr.equal (Project.extension p) (v "tex") | None -> false) in
  frame_list := (if show then Beamer.frames (doc_text ()) else []);
  Dom.set_prop select "hidden" (Jv.of_bool (not show || !frame_list = []));
  Dom.set_prop (el "new-frame") "hidden" (Jv.of_bool (not show));
  if not (Js.truthy (Dom.get_prop select "hidden")) then begin
    let line = cursor_line () in
    let rec index i = function
      | [] -> -1 | (f : Beamer.frame) :: r -> if line >= f.from && line <= f.to_ then i else index (i + 1) r in
    let current = index 0 !frame_list in
    let option = Jv.get Jv.global "Option" in
    let options = List.mapi (fun i (f : Beamer.frame) ->
        let title = match f.title with Some t when not (Jstr.is_empty t) -> t | _ -> v "(untitled)" in
        Jv.new' option [| Jv.of_jstr (Jstr.concat [ v (string_of_int (i + 1)); v ". "; title ]);
                          Jv.of_string (string_of_int i) |]) !frame_list in
    let options =
      if current < 0 then begin
        let o = Jv.new' option [| Jv.of_string "Frames…"; Jv.of_string "" |] in
        Jv.set o "disabled" Jv.true';
        o :: options
      end else options in
    El.set_children select (List.map El.of_jv options);
    Dom.set_prop select "value" (Jv.of_string (if current < 0 then "" else string_of_int current))
  end

let update_slides () =
  let s = Jv.get (meta ()) "slides" in
  let on = if Jv.is_none s then Beamer.is_beamer (main_text ()) else Js.truthy s in
  if on <> !slides then begin
    slides := on;
    El.set_at (v "aria-pressed") (Some (v (if on then "true" else "false"))) (el "slides");
    Dom.set_prop (el "present") "hidden" (Jv.of_bool (not on));
    Dom.set_prop (el "slide-window") "hidden"
      (Jv.of_bool (not on && not (Js.truthy (Jv.get (get "slideWindow") "open"))));
    let preview = preview () in
    ignore (Jv.call preview "setSingle" [| Jv.of_bool on |]);
    let zoom = Jv.get (meta ()) "zoom" in
    ignore (Jv.call preview "setZoom" [| if on then Jv.of_string "fit-page" else if Jv.is_none zoom then Jv.of_string "fit-width" else zoom |]);
    update_frames ();
    if on then follow ()
  end

let slide_page move =
  if not !slides || Jv.to_int (Dom.get_prop (el "pages") "clientHeight") = 0 then false
  else begin
    paged := true;
    goto (max 0 (min (current () + move) (count () - 1)));
    true
  end

let slide_key e =
  let m = Ev.to_jv e in
  let flag k = Js.truthy (Jv.get m k) in
  if not (flag "ctrlKey" || flag "altKey" || flag "metaKey") then begin
    let key = Jstr.to_string (Jv.to_jstr (Jv.get m "key")) in
    let moves = [ "ArrowDown", 1; "ArrowRight", 1; "PageDown", 1; " ", 1; "ArrowUp", -1; "ArrowLeft", -1; "PageUp", -1 ] in
    let target = match List.assoc_opt key moves with
      | Some move -> Some (current () + (if flag "shiftKey" && key = " " then -1 else move))
      | None -> if key = "Home" then Some 0 else if key = "End" then Some (count () - 1) else None in
    Option.iter (fun target ->
        Ev.prevent_default e;
        goto (max 0 (min target (count () - 1)))) target
  end

let scroll_into_view pos =
  Jv.call (Cm.get "EditorView") "scrollIntoView" [| Jv.of_int pos; Jv.obj [| "y", Jv.of_string "center" |] |]

let setup () =
  Dom.on' (el "slides") Ev.click (fun _ ->
      ignore (Jv.call (project ()) "setMeta" [| Jv.obj [| "slides", Jv.of_bool (not !slides) |] |]);
      update_slides ());
  Dom.on' (el "present") Ev.click (fun _ ->
      let pages = El.to_jv (el "pages") in
      let request = Jv.get pages "requestFullscreen" in
      if not (Jv.is_none request) then
        ignore (Jv.call (Jv.call pages "requestFullscreen" [||]) "then"
                  [| Jv.callback ~arity:1 (fun _ -> Jv.call pages "focus" [||]); Jv.callback ~arity:1 (fun _ -> Jv.undefined) |]));
  (* A click on a slide leaves the focus in the editor (to type at the
     place clicked), whose PageUp/PageDown move between slides (see
     slide_page). Without the editor, the preview takes the focus: arrows,
     PageUp/PageDown, Space, Home and End move between slides. *)
  Dom.on' (el "pages") Ev.click (fun _ ->
      if !slides then
        if source_hidden () then ignore (Jv.call (El.to_jv (el "pages")) "focus" [| Jv.obj [| "preventScroll", Jv.true' |] |])
        else ignore (Jv.call (editor ()) "focus" [||]));
  Dom.on' (el "pages") Ev.keydown (fun e -> if !slides then slide_key e);
  Dom.on' (el "frames") Ev.change (fun _ ->
      let i = Js.number (Jv.to_jstr (Dom.get_prop (el "frames") "value")) in
      match List.nth_opt !frame_list (if Float.is_integer i && i >= 0. then int_of_float i else -1) with
      | exception Invalid_argument _ -> ()
      | None -> ()
      | Some frame ->
        let editor = editor () in
        let pos = Jv.get (Jv.call (Jv.get (state ()) "doc") "line" [| Jv.of_int frame.from |]) "to" in
        ignore (Jv.call editor "dispatch" [| Jv.obj [| "selection", Jv.obj [| "anchor", pos |];
                                                      "effects", scroll_into_view (Jv.to_int pos) |] |]);
        ignore (Jv.call editor "focus" [||]);
        ignore (call "sendCursor" [||]);
        follow ());
  Dom.on' (el "new-frame") Ev.click (fun _ ->
      let editor = editor () in
      let doc = Jv.get (state ()) "doc" in
      let line = cursor_line () in
      let frame = List.find_opt (fun (f : Beamer.frame) -> line >= f.from && line <= f.to_) (Beamer.frames (doc_text ())) in
      let at = Jv.to_int (Jv.get (Jv.call doc "line" [| Jv.of_int (match frame with Some f -> f.to_ | None -> line) |]) "to") in
      let text = "\n\n\\begin{frame}{Title}\n  \n\\end{frame}" in
      let title = at + Js.index_of (v text) (v "Title") in
      ignore (Jv.call editor "dispatch" [| Jv.obj [|
          "changes", Jv.obj [| "from", Jv.of_int at; "insert", Jv.of_string text |];
          "selection", Jv.obj [| "anchor", Jv.of_int title; "head", Jv.of_int (title + 5) |];
          "effects", scroll_into_view title |] |]);
      ignore (Jv.call editor "focus" [||]))

let exports =
  let o = Jv.obj [|
      "setup", Jv.callback ~arity:1 (fun _ -> setup (); Jv.undefined);
      "updateSlides", Jv.callback ~arity:1 (fun _ -> update_slides (); Jv.undefined);
      "slideOfCursor", Jv.callback ~arity:1 (fun _ -> Js.nullable Jv.of_int (slide_of_cursor ()));
      "follow", Jv.callback ~arity:1 (fun _ -> follow (); Jv.undefined);
      "slidePage", Jv.callback ~arity:1 (fun m -> Jv.of_bool (slide_page (Jv.to_int m)));
      "slideKey", Jv.callback ~arity:1 (fun e -> slide_key (Ev.of_jv e); Jv.undefined);
      "updateFrames", Jv.callback ~arity:1 (fun _ -> update_frames (); Jv.undefined);
    |] in
  Js.getter o "on" (fun () -> Jv.of_bool !slides);
  Js.property o "followPending" ~get:(fun () -> Jv.of_bool !follow_pending)
    ~set:(fun x -> follow_pending := Js.truthy x; Jv.undefined);
  Js.property o "paged" ~get:(fun () -> Jv.of_bool !paged) ~set:(fun x -> paged := Js.truthy x; Jv.undefined);
  o
