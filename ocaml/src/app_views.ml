(* (A port of a section of the script of index.html.) *)

open Brr
open App

(* (a path as JavaScript tests it: "" is none) *)
let is_set = function Some p -> not (Jstr.is_empty p) | None -> false
let same_path a b = match a, b with
  | Some a, Some b -> Js.Str.equal a b
  | None, None -> true
  | _ -> false

(* path → the exact scroll position, while the text is the same *)
type scroll = { snapshot : Cm.Effect.t; doc : Cm.Text.t }
let scrolls : scroll Js.Tbl.t = Js.Tbl.create 16
let view_timer = Timer.create ()
let source_hidden () = El.prop El.Prop.hidden (el "source")
let clear_timer () = Timer.cancel view_timer
let views () = Option.value ~default:[] (Project.meta (project ())).views
let view_of path = List.find_map (fun (p, w) -> if Js.Str.equal p path then Some w else None) (views ())
let line_of doc n = Cm.Text.line doc (Int.max 1 (Int.min n (Cm.Text.lines doc)))

let save_view () =
  clear_timer ();
  let ed = editor () and path = open_path () in
  match path with
  | Some path when is_set (Some path) && not (source_hidden ()) && El.inner_h (Cm.View.scroll_dom ed) <> 0. ->
    let state = Cm.View.state ed in
    let doc = Cm.State.doc state in
    Js.Tbl.replace scrolls path { snapshot = Cm.View.scroll_snapshot ed; doc };
    (* (the first line on screen; during an update, CodeMirror does not
       let the layout be read: the line saved before) *)
    let top = match Cm.View.read_layout ed (fun () ->
        let height = (Dom.rect (Cm.View.scroll_dom ed)).top -. Cm.View.document_top ed +. 1. in
        (Cm.View.line_block_at_height ed height).from) with
      | Some from -> (Cm.Text.line_at doc from).number
      | None -> match view_of path with Some w -> w.top | None -> 1 in
    let head = Cm.Selection.head (Cm.Selection.main (Cm.State.selection state)) in
    if not (match view_of path with Some w -> w.top = top && w.head = head | None -> false) then begin
      let fresh = List.filter (fun (p, _) -> has_file p) (views ()) in
      let view = { Project.top; head } in
      let fresh =
        if List.exists (fun (p, _) -> Js.Str.equal p path) fresh
        then List.map (fun (p, w) -> p, if Js.Str.equal p path then view else w) fresh
        else fresh @ [ path, view ] in
      Project.set_meta (project ()) [ Views fresh ]
    end
  | _ -> ()

(* fresh: the state was just made (its cursor is the saved one) *)
let restore_view path fresh =
  let ed = editor () in
  let doc = Cm.State.doc (Cm.View.state ed) in
  match Js.Tbl.find_opt scrolls path with
  | Some scroll when Cm.Text.equal scroll.doc doc -> Cm.View.dispatch_effects ed [ scroll.snapshot ]
  | _ ->
    match view_of path with
    | None -> Cm.View.dispatch_effects ed [ Cm.View.scroll_into_view ~y:"start" 0 ]
    | Some view ->
      let top = (line_of doc view.top).from in
      Cm.View.dispatch ed ?anchor:(if fresh then Some (Int.min view.head (Cm.Text.length doc)) else None)
        ~effects:[ Cm.View.scroll_into_view ~y:"start" ~y_margin:0 top ]

(* Preview of files that are not text *)
let binary_url = ref None
let image_types = [ "png", "image/png"; "jpg", "image/jpeg"; "jpeg", "image/jpeg"; "gif", "image/gif"; "webp", "image/webp" ]
let show_binary path data =
  let box = el "binary" in
  Option.iter Blob_url.revoke !binary_url;
  binary_url := None;
  let length = match data with Some d -> Tarray.length d | None -> 0 in
  Dom.set_text box (match path with
      | Some p when is_set path ->
        Jstr.append p (Jstr.append (v ": ") (Jstr.append (Js_number.to_fixed (float length /. 1024.) 1) (v " KiB.")))
      | _ -> v "No file selected.");
  match path, data with
  | Some p, Some data when is_set path ->
    let ext = Jstr.to_string (Path.extension p) in
    (match List.find_map (fun (e, t) -> if String.equal e ext then Some t else None) image_types with
     | Some type_ ->
       let img = Dom.el "img" in
       let url = Blob_url.create (Uint8.to_blob ~type':(v type_) [ data ]) in
       binary_url := Some url;
       El.set_at At.Name.src (Some url) img;
       El.append_children box [ img ]
     | None ->
       if ext = "pdf" then
         ignore (Fut.map (function
             | Some (drawable : Images.drawable) when same_path (open_path ()) path ->
               Canvas.append box drawable.source
             | _ -> ())
             (Images.get (viewer ()).images (Jstr.to_string p) 1 1.5))
       else if Option.is_some (Zip.archive_kind p data) then
         ignore (Fut.map (function
             | Error err ->
               let message = Option.value ~default:(v "undefined") (Js_error.message_opt err) in
               El.append_children box [ El.txt (Jstr.concat [ v " Cannot read the archive: "; message; v "." ]) ]
             | Ok files ->
               if same_path (open_path ()) path then begin
                 let button = Dom.el "button" in
                 Dom.set_text button (v "Extract…");
                 Dom.on' button Ev.click (fun _ -> ignore (App_files.extract_zip p));
                 let list = Dom.el "ul" in
                 El.set_at At.Name.class' (Some (v "zip-list")) list;
                 El.set_children list (List.map (fun (name, _) -> let li = Dom.el "li" in Dom.set_text li name; li) files);
                 El.append_children box [ El.txt' (Printf.sprintf " %d file(s). " (List.length files)); button; list ]
               end)
             (Zip.read_archive p data)))
  | _ -> ()

(* (column: in bytes from 1, as the engine has it; a line or column 0 is
   none) *)
let open_file path line column =
  let path = match path with Some p when is_set path && not (has_file p) -> None | p -> p in
  let current = open_path () in
  (match path with Some p when is_set path && not (same_path path current) -> App_files.open_dirs_of p | _ -> ());
  let switched = not (same_path path current) in
  if is_set current && switched then save_view ();
  let ed = editor () in
  (match current with
   | Some c when is_set current && Js_map.mem states c -> Js_map.replace states c (Cm.View.state ed)
   | _ -> ());
  the_open_path := path;
  Project.set_meta (project ()) [ Open path ];
  Dom.set_text (el "file-title") (match path with None -> v "No file" | Some p -> p);
  let data = match path with Some p when is_set path -> file p | _ -> None in
  let text = match path with Some p when is_set path -> Project.is_text p data | _ -> false in
  El.set_prop El.Prop.hidden (not text) (el "source");
  El.set_prop El.Prop.hidden text (el "binary");
  (match path with
   | Some p when text ->
     let fresh = not (Js_map.mem states p) in
     Cm.View.set_state ed (state_of p);
     Cm.View.dispatch_effects ed [
       Cm.View.reconfigure (Lazy.force editor_theme) (if is_dark () then Cm.Extension.export "oneDark" else Cm.Extension.list []);
       Cm.View.reconfigure (Lazy.force editor_keys) !App_settings.keys;
       Cm.View.reconfigure (Lazy.force editor_spell) (App_spelling.spell_for (Some p)) ];
     (match line with
      | Some line when line <> 0 ->
        let doc = Cm.State.doc (Cm.View.state ed) in
        let at = line_of doc line in
        let pos = at.from
                  + (match column with
                      | Some column when column <> 0 ->
                        Int.min (Utf.units_of_bytes (Cm.Text.slice_string doc at.from at.to_) (column - 1)) (at.to_ - at.from)
                      | _ -> 0) in
        Cm.View.dispatch ed ~anchor:pos ~effects:[ Cm.View.scroll_into_view ~y:"center" pos ]
      | _ -> if switched || fresh then restore_view p fresh);
     Cm.View.focus ed;
     send_cursor ()
   | _ -> show_binary path data);
  App_files.render_files ();
  App_slides.update_frames ();
  if not (App_tags.opening_from_preview ()) then begin
    App_slides.follow ();
    App_tags.cursor_moved ();
    App_tags.mark_cursor ()
  end

let setup () =
  let ed = editor () in
  ignore (Dom.on ~opts:(Ev.listen_opts ~passive:true ()) (Cm.View.scroll_dom ed) Ev.scroll (fun _ ->
      Timer.after view_timer ~ms:500 save_view));
  ignore (Ev.listen (Ev.Type.void (v "pagehide")) (fun _ -> save_view ()) (Window.as_target G.window));
  ignore (Ev.listen Ev.visibilitychange (fun _ ->
      if Js.Str.equal (Document.visibility_state G.document) Document.Visibility_state.hidden then save_view ())
      (Document.as_target G.document))

let () = hooks.open_file <- open_file
