(* (A port of a section of the script of index.html.) *)

open Brr
open App

module J = Json_value

let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok

let review : Review.t option ref = ref None
let source_hidden () = El.prop El.Prop.hidden (el "source")
let state () = Cm.View.state (editor ())
let doc () = Cm.State.doc (state ())
let dispatch = Cm.View.dispatch
let error text = Js_error.v text
let scroll_into_view pos = Cm.View.scroll_into_view ~y:"center" pos
let panel_pane tab = Option.get (Dom.query (el "feedback-dialog") (Printf.sprintf ".pane[data-tab=%s]" tab))
let line_number doc pos = (Cm.Text.line_at doc pos).number

(* A file shown in the editor for AI assistance, the focus left where it
   was (the panel) *)
let show_file_keeping_focus path =
  if not (Option.equal Jstr.equal (open_path ()) (Some path) && not (source_hidden ())) then begin
    let focused = Document.active_el G.document in
    hooks.open_file (Some path) None None;
    match focused with
    | Some f when Dom_more.contains (el "feedback-dialog") f -> El.set_has_focus true f
    | _ -> ()
  end

(* A change of AI assistance: made once the user does not type *)
let ai_edits = ref 0
let ai_edit_idle_ms = 1500.
let rec wait_typing () =
  let left = !last_edit +. ai_edit_idle_ms -. performance_now () in
  if left > 0. then
    let* () = Fut.map Result.ok (Fut.tick ~ms:(Float.to_int left)) in
    wait_typing ()
  else ok ()
let wait_idle () =
  incr ai_edits;
  let fut, set = Fut.create () in
  App_outline.when_idle (Printf.sprintf "ai-edit %d" !ai_edits) (fun () -> set (Ok ()));
  fut

(* A file created by AI assistance: made empty (as New file), then its text
   typed in the editor, marked for review as a whole; → its path *)
let ai_create path text : Jstr.t Fut.or_error =
  let made = Path.normalize (Jstr.trim (if J.is_none path then Jstr.empty else J.text path)) in
  match made with
  | None -> Fut.return (Error (error (Jstr.append (J.text path) (v ": not a path in the project (relative, without ..)."))))
  | Some made ->
    let exists () = Error (error (Jstr.append made (v " exists: change it with edit_file."))) in
    if has_file made then Fut.return (exists ())
    else if not (Project.is_text made None) then Fut.return (Error (error (Jstr.append made (v ": not the name of a text file."))))
    else
      let* () = wait_typing () in
      let* () = wait_idle () in
      if has_file made then Fut.return (exists ())
      else begin
        Project.put_text (project ()) made Jstr.empty;
        App_files.open_dirs_of made;
        show_file_keeping_focus made;
        dispatch (editor ()) ~changes:[ { from = 0; to_ = None; insert = text } ] ~user_event:"ai.edit";
        Option.iter (fun r ->
            Review.add r made [ { id = 0; from = 0; to_ = Cm.Text.length (doc ());
                                  deleted = Jstr.empty; created = true } ]) !review;
        ok made
      end

(* A change of AI assistance: made once the user does not type, in the
   editor, marked for review; → the lines changed *)
let ai_edit path changes_of : (int * int) list Fut.or_error =
  let* () = wait_typing () in
  let* () = wait_idle () in
  let path_s = J.as_jstr path in
  if not (has_file path_s) then Fut.return (Error (error (Jstr.append (J.text path) (v " is no longer in the project."))))
  else begin
    show_file_keeping_focus path_s;
    let text = Cm.Text.to_string (doc ()) in
    match (changes_of text : Assist_tools.change list) with
    | [] -> ok []
    | changes ->
      let specs = List.map (fun (c : Assist_tools.change) -> { Cm.from = c.from; to_ = Some c.to_; insert = c.insert }) changes in
      let set = Cm.state_changes (state ()) specs in
      let placed = List.map (fun (c : Assist_tools.change) ->
          let from = Cm.Changes.map_pos set c.from (-1) in
          { Review.id = 0; from; to_ = from + Jstr.length c.insert;
            deleted = Js.Str.slice text c.from c.to_; created = false })
          changes in
      dispatch (editor ()) ~changes:specs ~user_event:"ai.edit" ~effects:[ scroll_into_view (List.hd placed).from ];
      Option.iter (fun r -> Review.add r path_s placed) !review;
      let d = doc () in
      ok (List.map (fun (h : Review.hunk) -> line_number d h.from, line_number d h.to_) placed)
  end

(* The provider of AI assistance (Settings), or what it lacks *)
let ai_provider () : Assist.provider =
  let ai = Settings.ai_json (Settings.ai (settings ())) in
  let config = Ai.settings_config (J.to_json ai) in
  (* (ai?.k: settings kept with an ai that is not an object have none) *)
  let provider = J.field ai "provider" in
  let key = Ai.load_key (Jstr.to_string (J.text provider)) in
  let models = J.field ai "models" in
  let model = if J.is_none models then J.undefined else J.get' models (J.text provider) in
  let model = if J.is_none model then "" else Jstr.to_string (J.as_jstr model) in
  match Ai.lacks config key with
  | Some `Url -> Missing (v "Enter the URL of the endpoint in")
  | Some `Key -> Missing (v "Enter your API key (kept for this tab, unless remembered) in")
  | None -> if model = "" then Missing (v "Choose a model in") else Ready { config; key; model }

(* Where the user is, for AI assistance (Assist_tools.where_text) *)
let where_now () : Assist_tools.where =
  let preview = preview () in
  let count = Preview.count preview in
  let on_screen = List.sort Int.compare (List.filter (fun i -> i < count) (Preview.visible preview)) in
  let slides frame slide = if !App_slides.slides then Some { Assist_tools.frame; slide } else None in
  let w : Assist_tools.where = {
    file = None; cursor = { line = 0; column = 0 }; selection = None; cursor_pages = None;
    preview = (Preview.current preview + 1, List.map (fun i -> i + 1) on_screen, count);
    slides = slides None None } in
  match open_path () with
  | Some path when not (source_hidden ()) ->
    let state = state () in
    let doc = Cm.State.doc state and sel = Cm.Selection.main (Cm.State.selection state) in
    let at pos : Assist_tools.place =
      let line = Cm.Text.line_at doc pos in
      { line = line.number; column = pos - line.from + 1 } in
    let cursor = at (Cm.Selection.head sel) in
    let selection =
      if Cm.Selection.empty sel then None
      else
        let text = Cm.Text.slice_string doc (Cm.Selection.from sel) (Cm.Selection.to_ sel) in
        let text = if Jstr.length text > 4000 then Jstr.append (Jstr.slice ~stop:4000 text) (v "\n[… cut: read the file for the rest]") else text in
        Some (at (Cm.Selection.from sel), at (Cm.Selection.to_ sel), text) in
    let line = cursor.line in
    let frame () =
      let rec find i = function
        | [] -> None
        | (f : Beamer.frame) :: r ->
          if line >= f.from && line <= f.to_ then
            Some { Assist_tools.number = i + 1; from = f.from; to_ = f.to_;
                   title = (match f.title with Some t when not (Jstr.is_empty t) -> Some t | _ -> None) }
          else find (i + 1) r in
      find 0 (Beamer.frames (Cm.Text.to_string doc)) in
    { w with
      file = Some path; cursor; selection;
      cursor_pages = (if Option.is_none (App_index.tag_index ()) then None
                      else Some (List.map (fun p -> p + 1) (App_index.pages_showing path line line)));
      slides = (if !App_slides.slides then slides (frame ()) (Option.map (fun s -> s + 1) (App_slides.slide_of_cursor ()))
                else None) }
  | _ -> w

let bundle_binary = Js.re ~flags:"i" {|\.(pfb|pfm|afm|otf|ttf|tfm|vf|fmt|png|jpe?g|pdf|eps|gz|zip|enc\.gz)$|}
let exn_error e = Js_error.v (Jstr.v (Printexc.to_string e))

(* The pages, for the tools: their sizes, their images, the source at a
   point, the places of a line *)
let page_size index : (float * float) Fut.or_error =
  Fut.map (function Ok (p : Xdv.result) -> Ok (p.pwidth, p.pheight) | Error e -> Error (exn_error e))
    (Render.layout (viewer ()) index)

(* (as printed: not in the colors of a dark theme) *)
let page_image index width region : Assist_tools.image Fut.or_error =
  let* page_w, _ = page_size index in
  let dpr = let d = Dom_window.device_pixel_ratio Dom_window.global in if d = 0. || Float.is_nan d then 1. else d in
  let width = float width in
  let page_width = match region with Some r -> width *. page_w /. (r.(2) -. r.(0)) | None -> width in
  let canvas = Canvas.create_canvas () in
  let* _ = Fut.map (Result.map_error exn_error)
      (Render.render_page ~zoom:(Render.Fit (fun w -> page_width /. (w *. 96. /. 72. *. dpr))) (viewer ()) index canvas) in
  let canvas = match region with
    | None -> canvas
    | Some r ->
      let k = Canvas.width canvas /. page_w in
      let part = Canvas.create_canvas () in
      Canvas.set_width part (Float.round ((r.(2) -. r.(0)) *. k));
      Canvas.set_height part (Float.round ((r.(3) -. r.(1)) *. k));
      let w = Canvas.width part and h = Canvas.height part in
      Brr_canvas.C2d.draw_sub_image_in_rect (Brr_canvas.C2d.get_context part)
        (Brr_canvas.C2d.image_src_of_el (Brr_canvas.Canvas.to_el canvas))
        ~sx:(r.(0) *. k) ~sy:(r.(1) *. k) ~sw:w ~sh:h ~x:0. ~y:0. ~w ~h;
      part in
  let* blob = Brr_canvas.Canvas.to_blob ~encode:(Brr_canvas.Canvas.image_encode ~type':(v "image/png") ()) canvas in
  let* url = match blob with
    | Some blob -> Blob.data_uri blob
    | None -> Fut.return (Error (Js_error.v (v "The page could not be made a PNG."))) in
  ok { Assist_tools.media_type = v "image/png"; data = Jstr.slice ~start:(Js.index_of url (v ",") + 1) url }

let source_at index x y =
  match App_index.tags_of index with
  | None -> ok `No_tags
  | Some tags ->
    Fut.map (fun glyphs ->
        match Tags.source_at tags glyphs x y App_index.source with
        | None -> Ok `Nothing
        | Some found ->
          Ok (`Found { Assist_tools.source_path = App_engine.project_file found.file;
                       line = found.line; column = found.column }))
      (App_index.page_glyphs index)

let places_of path line =
  match App_index.tag_index () with
  | None -> ok None
  | Some _ ->
    let line = J.as_int line and path = J.as_jstr path in
    let text = Project.decode_text (match App_index.text_of path with
        | Some b -> b | None -> Tarray.create Tarray.Uint8 0) in
    let text = match List.nth_opt (Jstr.cuts ~sep:(v "\n") text) (line - 1) with Some t -> t | None -> Jstr.empty in
    (* (in code points) *)
    let length = Array.length (Js.chars text) in
    let rec go acc = function
      | [] -> ok (Some (List.rev acc))
      | page :: rest ->
        Fut.bind (App_index.page_glyphs page) (fun _ ->
            let rects = match App_index.tags_of page, App_index.page page with
              | Some tags, Some p -> Tags.range_rects tags p.entries p.glyphs path line 0 line length App_index.source
              | _ -> [] in
            let rects = List.map (fun (r : Tags.rect) -> { Assist_tools.x0 = r.x0; y0 = r.y0; x1 = r.x1; y1 = r.y1 }) rects in
            go ((page, rects) :: acc) rest) in
    go [] (App_index.pages_showing path line line)

(* What the tools of AI assistance see of the app *)
let tools_app : Assist_tools.app = {
  files = (fun () ->
      List.map (fun path ->
          let data = file path in
          { Assist_tools.path = path; size = (match data with Some d -> Tarray.length d | None -> 0);
            text = Project.is_text path data })
        (Project.paths (project ())));
  main;
  text = (fun path ->
      match file (J.text path) with
      | Some data when Project.is_text (J.text path) (Some data) ->
        if (match open_path () with Some p -> J.equal_jstr path p | None -> J.equal path J.null)
        then Some (Cm.Text.to_string (doc ()))
        else
          Some (match Js_map.find_opt states (J.as_jstr path) with
              | Some st -> Cm.Text.to_string (Cm.State.doc st)
              | None -> Project.decode_text data)
      | _ -> None);
  problems = (fun () ->
      List.map (fun (_, (p : Diagnostics.problem)) ->
          { Assist_tools.severity = v (Diagnostics.severity_name p.severity);
            file = (match p.file with Some f when not (Jstr.is_empty f) -> Some f | _ -> None);
            line = (match p.line with Some l when l <> 0 -> Some l | _ -> None);
            message = p.message })
        !problems);
  log = (fun () -> decode (log_shown ()));
  status = (fun () -> v (match !mark_state with
      | "busy" -> "compiling" | "ok" -> "compiled" | "error" -> "failed" | _ -> "undefined"));
  edit = ai_edit;
  create = ai_create;
  compiled = (fun () -> Fut.map Result.ok (App_compile.idle ()));
  where = where_now;
  pages = {
    count = (fun () -> Array.length (viewer ()).doc.pages);
    size = page_size;
    image = page_image;
    source_at;
    places_of;
  };
  bundle_text = (fun name ->
      if Js.test bundle_binary (J.text name) then Fut.return (Error (error (Jstr.append (J.text name) (v " is not a text file."))))
      else Fut.map (fun data -> Ok (Option.map Project.decode_text data))
          (Prefetch.get App_preview.bundle_files (Jstr.to_string (J.as_jstr name))));
  bundle_names = (fun () -> Fut.map (fun names -> Ok (Array.to_list (Array.map Jstr.v names))) (App_preview.bundle_names ()));
}

(* The conversation of AI assistance about the project, kept in this
   browser *)
let conversation_store : Assist.store =
  let key () = Jstr.to_string (ai_conversation_key (Project.id (project ()))) in
  { load = (fun () ->
        match Local_storage.get_item (key ()) with
        | Some s -> Option.value (J.parse s) ~default:J.null
        | None -> J.null);
    save = (fun data ->
        try
          if J.truthy data && J.as_int (J.get (J.get data "history") "length") > 0 then
            Local_storage.set_item_exn (key ()) (J.stringify data)
          else Local_storage.remove_item_exn (key ())
        with Js_error.Error e ->
          Console.warn [ v "AI assistance: the conversation is not kept:"; Js_error.message e ]) }

(* The buttons that open the panel (one in the sidebar, one in the header
   of smaller screens): what it has, the messages of the chat not read *)
let chat_unread = ref (fun () -> 0)
let feedback_unread = ref (fun () -> 0)
let blink_buttons = ref (fun () -> ())
let render_buttons (panel : Panel.t) =
  let tabs = panel.tabs () and chat = !chat_unread () and feedback = !feedback_unread () in
  let unread = chat + feedback in
  let count name n = if n > 0 then Printf.sprintf "%s (%d)" name n else name in
  let name = function
    | "chat" -> count "Chat" chat
    | "feedback" -> count "Feedback" feedback | "ai" -> "AI" | t -> t in
  Option.iter (fun b -> Dom.set_text b (v (name "feedback")))
    (Dom.query (el "feedback-dialog") ".tabs [data-tab=feedback]");
  let what = function
    | "chat" -> "write to the people editing this project" | "feedback" -> "tell us what works and what does not"
    | "ai" -> "ask the model of your provider about the document" | _ -> "" in
  let label = v (String.concat " · " (List.map name tabs)) in
  let title = match tabs with
    | [] -> ""
    | t :: r -> String.capitalize_ascii (String.concat "; " (what t :: List.map what r)) in
  List.iter (fun b ->
      Dom.set_text b label;
      El.set_prop El.Prop.title (v title) b;
      El.set_prop El.Prop.hidden (List.is_empty tabs) b;
      El.set_class (v "unread") (unread > 0) b)
    [ el "feedback-sidebar"; el "feedback-open" ];
  El.set_prop El.Prop.hidden (List.is_empty tabs) (el "feedback-box")
let render_buttons_ref = ref (fun () -> ())
let refresh_buttons () = !render_buttons_ref ()

let animationend : Ev.Type.void Ev.type' = Ev.Type.void (v "animationend")

let setup () =
  let ed () = editor () in
  let r = Review.create ~decoration:(Cm.Decoration.default ()) ~view_plugin:(Cm.View_plugin.default ())
      (* (none open: no path of the project) *)
      ~path:(fun () -> Option.value (open_path ()) ~default:Jstr.empty)
      ~restore:(fun path from to_ text ->
          show_file_keeping_focus path;
          let doc = doc () in
          let len = Cm.Text.length doc in
          let from = Int.min from len in
          let to_ = Int.min (Int.max to_ from) len in
          let inserted = Cm.Text.slice_string doc from to_ in
          dispatch (ed ()) ~changes:[ { from; to_ = Some to_; insert = text } ] ~user_event:"ai.undo";
          line_number (Cm.State.doc (Cm.View.state (ed ()))) from, inserted)
      (* (its folder too, when left empty: the model made it) *)
      ~remove:(fun path -> Project.remove (project ()) path)
      ~changed:(fun () ->
          if not (source_hidden ()) then dispatch (ed ());
          Option.iter (fun (a : Assist.t) -> a.reviewed ()) !the_assist) in
  review := Some r;
  let buttons = List.map el [ "feedback-sidebar"; "feedback-open" ] in
  blink_buttons := (fun () ->
      List.iter (fun b ->
          if not (El.prop El.Prop.hidden b) then begin
            El.set_class (v "blink") false b;
            ignore (El.offset_w b); (* restarts the animation *)
            El.set_class (v "blink") true b
          end) buttons);
  (* Closed: the buttons that open it again blink *)
  let panel = Panel.setup (el "feedback-dialog") ~closed:(Some (fun () -> !blink_buttons ())) in
  (* (its tabs enabled or not: the buttons say which) *)
  let panel = { panel with enable = (fun name on -> panel.enable name on; render_buttons panel) } in
  render_buttons_ref := (fun () -> render_buttons panel);
  the_panel := Some panel;
  List.iter (fun b ->
      Dom.on' b animationend (fun _ -> El.set_class (v "blink") false b);
      (* (at the chat when it has new messages, else at the feedback when we
         sent some) *)
      Dom.on' b Ev.click (fun _ ->
          panel.open_ (if !chat_unread () > 0 then Some "chat"
                       else if !feedback_unread () > 0 then Some "feedback" else None)))
    buttons;
  let bundle = (bundle ()) in
  (match Config.feedback_url () with
   | Some url ->
    let dialog = el "feedback-dialog" in
    (* (in sight: the panel open, not collapsed, at the feedback) *)
    let shown () =
      Dom_more.is_open dialog && not (El.class' (v "collapsed") dialog)
      && (match Dom.data dialog "tab" with Some t -> Jstr.equal t (v "feedback") | None -> false) in
    let f = Feedback.setup_feedback (panel_pane "feedback") ~url:(Jstr.to_string url) ~news:"news.json"
        ~version:(Jstr.to_string (Config.version ())) ~bundle:(fun () -> v bundle.name)
        ~crashes:(Option.is_some (Config.crash_url ()))
        ~settings:(Some (fun () -> El.click (el "settings")))
        ~unread_changed:(fun () -> render_buttons panel) ~shown in
    feedback_unread := f.unread;
    Dom_more.on_attributes dialog [ "open"; "class"; "data-tab" ] f.mark_read;
    panel.enable "feedback" true
   | None -> ());
  the_assist := Some (Assist.setup (panel_pane "ai")
      ~provider:ai_provider
      ~tools:(Assist_tools.tools tools_app)
      ~where:(fun () -> Assist_tools.where_text (where_now ()))
      ~about:(fun () ->
          Jstr.concat [ v "The project \""; Project.name (project ()); v "\" is compiled with ";
                        engine_title (engine ()); v " and "; v bundle.title; v "." ])
      ~settings:(fun () -> App_settings.show_settings (Some "ai"))
      ~changed:panel.refresh
      ~review:r
      ~show:(fun (path, _, from) ->
          open_file path;
          App_layout.reveal "edit";
          let pos = Int.min from (Cm.Text.length (doc ())) in
          dispatch (editor ()) ~anchor:pos ~effects:[ scroll_into_view pos ])
      ~store:conversation_store);
  App_settings.enable_ai ();
  refresh_buttons ();
  (* Open at first, as it was left since; not over the editor of a small
     screen (not on a first visit: the welcome, then the panel at the next
     one) *)
  panel.restore (Option.is_some (Config.feedback_url ())
                 && Dom_more.Media_query.matches (Dom_more.Media_query.v "(min-width: 600px)")
                 && not !first_visit)
