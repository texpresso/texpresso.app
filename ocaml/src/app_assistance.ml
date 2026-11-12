(* (A port of a section of the script of index.html.) *)

open Brr
open App

(* The path of the file open, or null *)
let open_path_js () = Js.nullable Jv.of_jstr (open_path ())

let ( let* ) = Sync.( let* )
let ok = Sync.ok

let review : Review.t option ref = ref None
let source_hidden () = Js.truthy (Dom.get_prop (el "source") "hidden")
let has_file p = has_file (Jv.to_jstr p)
let doc () = Jv.get (Jv.get (editor ()) "state") "doc"
let dispatch o = ignore (Jv.call (editor ()) "dispatch" [| Jv.obj o |])
let error text = Jv.Error.v text
let new_promise f = Jv.new' (Jv.get Jv.global "Promise") [| Jv.callback ~arity:1 (fun resolve -> f resolve; Jv.undefined) |]
let scroll_into_view pos = Jv.call (Cm.get "EditorView") "scrollIntoView" [| pos; Jv.obj [| "y", Jv.of_string "center" |] |]
let panel_pane tab = Option.get (Dom.query (el "feedback-dialog") (Printf.sprintf ".pane[data-tab=%s]" tab))
let line_number doc pos = Jv.to_int (Jv.get (Jv.call doc "lineAt" [| Jv.of_int pos |]) "number")

(* A file shown in the editor for AI assistance, the focus left where it
   was (the panel) *)
let show_file_keeping_focus path =
  if not (Jv.strict_equal (open_path_js ()) path && not (source_hidden ())) then begin
    let focused = Jv.get (Jv.get Jv.global "document") "activeElement" in
    hooks.open_file (if Jv.is_none path then None else Some (Jv.to_jstr path)) None None;
    if Js.truthy focused && Jv.to_bool (Jv.call (El.to_jv (el "feedback-dialog")) "contains" [| focused |]) then
      ignore (Jv.call focused "focus" [||])
  end

(* A change of AI assistance: made once the user does not type *)
let ai_edits = ref 0
let ai_edit_idle_ms = 1500.
let rec wait_typing () =
  let left = !last_edit +. ai_edit_idle_ms -. performance_now () in
  if left > 0. then
    let* _ = Js_error.await (new_promise (fun resolve -> ignore (Jv.call Jv.global "setTimeout" [| resolve; Jv.of_float left |]))) in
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
  let path = Json_value.to_json path in
  let made = Project.normalize_path (Jstr.trim (if Jv.is_none path then Jstr.empty else str path)) in
  match made with
  | None -> Fut.return (Error (error (Jstr.append (str path) (v ": not a path in the project (relative, without ..)."))))
  | Some made ->
    let exists () = Error (error (Jstr.append made (v " exists: change it with edit_file."))) in
    if has_file (Jv.of_jstr made) then Fut.return (exists ())
    else if not (Project.is_text made None) then Fut.return (Error (error (Jstr.append made (v ": not the name of a text file."))))
    else
      let* () = wait_typing () in
      let* () = wait_idle () in
      if has_file (Jv.of_jstr made) then Fut.return (exists ())
      else begin
        Project.put_text (project ()) made Jstr.empty;
        App_files.open_dirs_of made;
        show_file_keeping_focus (Jv.of_jstr made);
        dispatch [| "changes", Jv.obj [| "from", Jv.of_int 0; "insert", Jv.of_jstr text |]; "userEvent", Jv.of_string "ai.edit" |];
        Option.iter (fun r ->
            Review.add r made [ { id = 0; from = 0; to_ = Jv.to_int (Jv.get (doc ()) "length");
                                  deleted = Jstr.empty; created = true } ]) !review;
        ok made
      end

(* A change of AI assistance: made once the user does not type, in the
   editor, marked for review; → the lines changed *)
let ai_edit path changes_of : (int * int) list Fut.or_error =
  let path = Json_value.to_json path in
  let* () = wait_typing () in
  let* () = wait_idle () in
  if not (has_file path) then Fut.return (Error (error (Jstr.append (str path) (v " is no longer in the project."))))
  else begin
    show_file_keeping_focus path;
    let text = Jv.to_jstr (Jv.call (doc ()) "toString" [||]) in
    match (changes_of text : Assist_tools.change list) with
    | [] -> ok []
    | changes ->
      let set = Jv.call (Jv.get (editor ()) "state") "changes" [| Jv.of_list (fun (c : Assist_tools.change) ->
          Jv.obj [| "from", Jv.of_int c.from; "to", Jv.of_int c.to_; "insert", Jv.of_jstr c.insert |]) changes |] in
      let placed = List.map (fun (c : Assist_tools.change) ->
          let from = Jv.to_int (Jv.call set "mapPos" [| Jv.of_int c.from; Jv.of_int (-1) |]) in
          { Review.id = 0; from; to_ = from + Jstr.length c.insert;
            deleted = Js.Str.slice text c.from c.to_; created = false })
          changes in
      dispatch [| "changes", set; "userEvent", Jv.of_string "ai.edit";
                  "effects", scroll_into_view (Jv.of_int (List.hd placed).from) |];
      Option.iter (fun r -> Review.add r (Jv.to_jstr path) placed) !review;
      let d = doc () in
      ok (List.map (fun (h : Review.hunk) -> line_number d h.from, line_number d h.to_) placed)
  end

(* The provider of AI assistance (Settings), or what it lacks *)
let ai_provider () : Assist.provider =
  let ai = Jv.get (settings ()) "ai" in
  let config = Ai.settings_config ai in
  let provider = Jv.get ai "provider" in
  let key = Ai.load_key (Jv.to_string provider) in
  let models = Jv.get ai "models" in
  let model = if Jv.is_none models then Jv.undefined else Jv.get' models (str provider) in
  let model = if Jv.is_none model then "" else Jv.to_string model in
  if not (Js.test (Js.re {|^https?:\/\/|}) (v config.url)) then Missing (v "Enter the URL of the endpoint in")
  else if config.needs_key && key = "" then Missing (v "Enter your API key (kept for this tab, unless remembered) in")
  else if model = "" then Missing (v "Choose a model in")
  else Ready { config; key; model }

(* Where the user is, for AI assistance (Assist_tools.where_text) *)
let where_now () : Assist_tools.where =
  let preview = preview () in
  let count = Preview.count preview in
  let on_screen = List.sort Int.compare (List.filter (fun i -> i < count) preview.visible) in
  let slides frame slide = if !App_slides.slides then Some { Assist_tools.frame; slide } else None in
  let w : Assist_tools.where = {
    file = None; cursor = { line = 0; column = 0 }; selection = None; cursor_pages = None;
    preview = (preview.current + 1, List.map (fun i -> i + 1) on_screen, count);
    slides = slides None None } in
  let path = open_path_js () in
  if not (Js.truthy path && not (source_hidden ())) then w
  else begin
    let state = Jv.get (editor ()) "state" in
    let doc = Jv.get state "doc" and sel = Jv.get (Jv.get state "selection") "main" in
    let at pos : Assist_tools.place =
      let line = Jv.call doc "lineAt" [| pos |] in
      { line = Jv.to_int (Jv.get line "number"); column = Jv.to_int pos - Jv.to_int (Jv.get line "from") + 1 } in
    let cursor = at (Jv.get sel "head") in
    let selection =
      if Js.truthy (Jv.get sel "empty") then None
      else
        let text = Jv.to_jstr (Jv.call doc "sliceString" [| Jv.get sel "from"; Jv.get sel "to" |]) in
        let text = if Jstr.length text > 4000 then Jstr.append (Jstr.slice ~stop:4000 text) (v "\n[… cut: read the file for the rest]") else text in
        Some (at (Jv.get sel "from"), at (Jv.get sel "to"), text) in
    let line = cursor.line in
    let frame () =
      let rec find i = function
        | [] -> None
        | (f : Beamer.frame) :: r ->
          if line >= f.from && line <= f.to_ then
            Some { Assist_tools.number = i + 1; from = f.from; to_ = f.to_;
                   title = (match f.title with Some t when not (Jstr.is_empty t) -> Some t | _ -> None) }
          else find (i + 1) r in
      find 0 (Beamer.frames (Jv.to_jstr (Jv.call doc "toString" [||]))) in
    { w with
      file = Some (str path); cursor; selection;
      cursor_pages = (if Option.is_none (App_index.tag_index ()) then None
                      else Some (List.map (fun p -> p + 1) (App_index.pages_showing (Jv.to_jstr path) line line)));
      slides = (if !App_slides.slides then slides (frame ()) (Option.map (fun s -> s + 1) (App_slides.slide_of_cursor ()))
                else None) }
  end

let bundle_binary = Js.re ~flags:"i" {|\.(pfb|pfm|afm|otf|ttf|tfm|vf|fmt|png|jpe?g|pdf|eps|gz|zip|enc\.gz)$|}
let exn_error e = Jv.Error.v (Jstr.v (Printexc.to_string e))

(* The pages, for the tools: their sizes, their images, the source at a
   point, the places of a line *)
let page_size index : (float * float) Fut.or_error =
  Fut.map (function Ok (p : Xdv.result) -> Ok (p.pwidth, p.pheight) | Error e -> Error (exn_error e))
    (Render.layout (viewer ()) index)

(* (as printed: not in the colors of a dark theme) *)
let page_image index width region : Assist_tools.image Fut.or_error =
  let* page_w, _ = page_size index in
  let dpr = let d = Jv.to_float (Jv.get Jv.global "devicePixelRatio") in if d = 0. || Float.is_nan d then 1. else d in
  let width = float width in
  let page_width = match region with Some r -> width *. page_w /. (r.(2) -. r.(0)) | None -> width in
  let canvas = El.to_jv (Dom.el "canvas") in
  let* _ = Fut.map (Result.map_error exn_error)
      (Render.render_page ~zoom:(Render.Fit (fun w -> page_width /. (w *. 96. /. 72. *. dpr))) (viewer ()) index (Brr_canvas.Canvas.of_jv canvas)) in
  let canvas = match region with
    | None -> canvas
    | Some r ->
      let k = Jv.to_float (Jv.get canvas "width") /. page_w in
      let part = El.to_jv (Dom.el "canvas") in
      Jv.set part "width" (Jv.of_float (Float.round ((r.(2) -. r.(0)) *. k)));
      Jv.set part "height" (Jv.of_float (Float.round ((r.(3) -. r.(1)) *. k)));
      ignore (Jv.call (Jv.call part "getContext" [| Jv.of_string "2d" |]) "drawImage"
                [| canvas; Jv.of_float (r.(0) *. k); Jv.of_float (r.(1) *. k); Jv.get part "width"; Jv.get part "height";
                   Jv.of_int 0; Jv.of_int 0; Jv.get part "width"; Jv.get part "height" |]);
      part in
  let* blob = Js_error.await (new_promise (fun resolve -> ignore (Jv.call canvas "toBlob" [| resolve; Jv.of_string "image/png" |]))) in
  let* url = Js_error.await (new_promise (fun resolve ->
      let reader = Jv.new' (Jv.get Jv.global "FileReader") [||] in
      Jv.set reader "onload" (Jv.callback ~arity:1 (fun _ -> ignore (Jv.apply resolve [| Jv.get reader "result" |]); Jv.undefined));
      ignore (Jv.call reader "readAsDataURL" [| blob |]))) in
  let url = Jv.to_jstr url in
  ok { Assist_tools.media_type = v "image/png"; data = Jstr.slice ~start:(Js.index_of url (v ",") + 1) url }

let source_at index x y =
  match App_index.tag_index () with
  | None -> ok `No_tags
  | Some tags ->
    Fut.map (fun glyphs ->
        match Tags.source_at tags glyphs x y App_index.text_of with
        | None -> Ok `Nothing
        | Some found ->
          Ok (`Found { Assist_tools.source_path = App_engine.project_file found.file;
                       line = found.line; column = found.column }))
      (App_index.page_glyphs index)

let places_of path line =
  match App_index.tag_index () with
  | None -> ok None
  | Some tags ->
    let line = Jv.to_int (Json_value.to_json line) and path = Jv.to_jstr (Json_value.to_json path) in
    let text = Project.decode_text (match App_index.text_of path with
        | Some b -> b | None -> Tarray.create Tarray.Uint8 0) in
    let text = match List.nth_opt (Jstr.cuts ~sep:(v "\n") text) (line - 1) with Some t -> t | None -> Jstr.empty in
    (* (in code points) *)
    let length = Jv.to_int (Jv.get (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.of_jstr text |]) "length") in
    let rec go acc = function
      | [] -> ok (Some (List.rev acc))
      | page :: rest ->
        Fut.bind (App_index.page_glyphs page) (fun glyphs ->
            let rects = List.map (fun (r : Tags.rect) -> { Assist_tools.x0 = r.x0; y0 = r.y0; x1 = r.x1; y1 = r.y1 })
                (Tags.range_rects tags glyphs path line 0 line length App_index.text_of) in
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
  text = (fun path -> let path = Json_value.to_json path in
      match file (str path) with
      | Some data when Project.is_text (str path) (Some data) ->
        if Jv.strict_equal path (open_path_js ()) then Some (Jv.to_jstr (Jv.call (doc ()) "toString" [||]))
        else
          let st = Jv.call states "get" [| path |] in
          Some (if not (Jv.is_none st) then Jv.to_jstr (Jv.call (Jv.get st "doc") "toString" [||])
                else Project.decode_text data)
      | _ -> None);
  problems = (fun () ->
      List.map (fun (_, (p : Diagnostics.problem)) ->
          { Assist_tools.severity = v (Diagnostics.severity_name p.severity);
            file = (match p.file with Some f when not (Jstr.is_empty f) -> Some f | _ -> None);
            line = (match p.line with Some l when l <> 0 -> Some l | _ -> None);
            message = p.message })
        !problems);
  log = (fun () -> decode (log_shown ()));
  status = (fun () -> v (match Jv.to_string ((Jv.of_string !mark_state)) with
      | "busy" -> "compiling" | "ok" -> "compiled" | "error" -> "failed" | _ -> "undefined"));
  edit = ai_edit;
  create = ai_create;
  compiled = (fun () -> Fut.map (Result.map ignore) (Js_error.await (App_compile.idle ())));
  where = where_now;
  pages = {
    count = (fun () -> Array.length (viewer ()).doc.pages);
    size = page_size;
    image = page_image;
    source_at;
    places_of;
  };
  bundle_text = (fun name -> let name = Json_value.to_json name in
      if Js.test bundle_binary (str name) then Fut.return (Error (error (Jstr.append (str name) (v " is not a text file."))))
      else Fut.map (fun data -> Ok (Option.map Project.decode_text data))
          (Prefetch.get App_preview.bundle_files (Jv.to_string name)));
  bundle_names = (fun () -> Fut.map (fun names -> Ok (Array.to_list (Array.map Jstr.v names))) (App_preview.bundle_names ()));
}

(* The conversation of AI assistance about the project, kept in this
   browser *)
let conversation_store : Assist.store =
  let key () = Jv.of_jstr (ai_conversation_key (project ()).id) in
  let storage () = Jv.get Jv.global "localStorage" in
  { load = (fun () ->
        Json_value.of_json (try Jv.call (Jv.get Jv.global "JSON") "parse" [| Jv.call (storage ()) "getItem" [| key () |] |]
        with Jv.Error _ -> Jv.null));
    save = (fun data -> let data = Json_value.to_json data in
        try
          if Js.truthy data && Jv.to_int (Jv.get (Jv.get data "history") "length") > 0 then
            ignore (Jv.call (storage ()) "setItem" [| key (); Jv.call (Jv.get Jv.global "JSON") "stringify" [| data |] |])
          else ignore (Jv.call (storage ()) "removeItem" [| key () |])
        with Jv.Error e ->
          Console.warn [ Jv.of_string "AI assistance: the conversation is not kept:"; Jv.of_jstr (Jv.Error.message e) ]) }

(* The buttons that open the panel (one in the sidebar, one in the header
   of smaller screens): what it has, the messages of the chat not read *)
let chat_unread = ref (fun () -> 0)
let blink_buttons = ref (fun () -> ())
let render_buttons (panel : Feedback.panel) =
  let tabs = panel.tabs () and unread = !chat_unread () in
  let name = function
    | "chat" -> if unread > 0 then Printf.sprintf "Chat (%d)" unread else "Chat"
    | "feedback" -> "Feedback" | "ai" -> "AI" | t -> t in
  let what = function
    | "chat" -> "write to the people editing this project" | "feedback" -> "tell us what works and what does not"
    | "ai" -> "ask the model of your provider about the document" | _ -> "" in
  let label = v (String.concat " · " (List.map name tabs)) in
  let title = match tabs with
    | [] -> ""
    | t :: r -> String.capitalize_ascii (String.concat "; " (what t :: List.map what r)) in
  List.iter (fun b ->
      Dom.set_text b label;
      Dom.set_prop b "title" (Jv.of_string title);
      Dom.set_prop b "hidden" (Jv.of_bool (List.is_empty tabs));
      El.set_class (v "unread") (unread > 0) b)
    [ el "feedback-sidebar"; el "feedback-open" ];
  Dom.set_prop (el "feedback-box") "hidden" (Jv.of_bool (List.is_empty tabs))
let render_buttons_ref = ref (fun () -> ())
let refresh_buttons () = !render_buttons_ref ()

let setup () =
  let ed () = editor () in
  let r = Review.create ~decoration:(Cm.get "Decoration") ~view_plugin:(Cm.get "ViewPlugin")
      ~path:(fun () -> Jv.to_jstr (open_path_js ()))
      ~restore:(fun path from to_ text ->
          show_file_keeping_focus (Jv.of_jstr path);
          let doc = doc () in
          let len = Jv.to_int (Jv.get doc "length") in
          let from = Int.min from len in
          let to_ = Int.min (Int.max to_ from) len in
          let inserted = Jv.to_jstr (Jv.call doc "sliceString" [| Jv.of_int from; Jv.of_int to_ |]) in
          dispatch [| "changes", Jv.obj [| "from", Jv.of_int from; "to", Jv.of_int to_; "insert", Jv.of_jstr text |];
                      "userEvent", Jv.of_string "ai.undo" |];
          line_number (Jv.get (Jv.get (ed ()) "state") "doc") from, inserted)
      (* (its folder too, when left empty: the model made it) *)
      ~remove:(fun path -> Project.remove (project ()) path)
      ~changed:(fun () ->
          if not (source_hidden ()) then ignore (Jv.call (ed ()) "dispatch" [| Jv.obj [||] |]);
          Option.iter (fun (a : Assist.t) -> a.reviewed ()) !the_assist) in
  review := Some r;
  let buttons = List.map el [ "feedback-sidebar"; "feedback-open" ] in
  blink_buttons := (fun () ->
      List.iter (fun b ->
          if not (Js.truthy (Dom.get_prop b "hidden")) then begin
            El.set_class (v "blink") false b;
            ignore (Dom.get_prop b "offsetWidth"); (* restarts the animation *)
            El.set_class (v "blink") true b
          end) buttons);
  (* Closed: the buttons that open it again blink *)
  let panel = Feedback.setup_panel (el "feedback-dialog") ~closed:(Some (fun () -> !blink_buttons ())) in
  (* (its tabs enabled or not: the buttons say which) *)
  let panel = { panel with enable = (fun name on -> panel.enable name on; render_buttons panel) } in
  render_buttons_ref := (fun () -> render_buttons panel);
  the_panel := Some panel;
  List.iter (fun b ->
      ignore (Jv.call (El.to_jv b) "addEventListener" [| Jv.of_string "animationend"; Jv.callback ~arity:1 (fun _ ->
          El.set_class (v "blink") false b; Jv.undefined) |]);
      (* (at the chat when it has new messages) *)
      Dom.on' b Ev.click (fun _ -> panel.open_ (if !chat_unread () > 0 then Some "chat" else None)))
    buttons;
  let bundle = (bundle ()) in
  if Js.truthy (Config.get "FEEDBACK_URL") then begin
    Feedback.setup_feedback (panel_pane "feedback") ~url:(Jv.to_string (Config.get "FEEDBACK_URL"))
      ~version:(Jstr.to_string (str (Config.get "VERSION"))) ~bundle:(fun () -> str (Jv.get bundle "name"))
      ~crashes:(Js.truthy (Config.get "CRASH_URL"))
      ~settings:(Some (fun () -> ignore (Jv.call (El.to_jv (el "settings")) "click" [||])));
    panel.enable "feedback" true
  end;
  the_assist := Some (Assist.setup (panel_pane "ai")
      ~provider:ai_provider
      ~tools:(Assist_tools.tools tools_app)
      ~where:(fun () -> Assist_tools.where_text (where_now ()))
      ~about:(fun () ->
          Jstr.concat [ v "The project \""; (project ()).name; v "\" is compiled with ";
                        str (Jv.call (Config.get "ENGINES") "get" [| (Jv.of_jstr (engine ())) |]); v " and "; str (Jv.get bundle "title"); v "." ])
      ~settings:(fun () -> App_settings.show_settings (Jv.of_string "ai"))
      ~changed:panel.refresh
      ~review:r
      ~show:(fun (path, _, from) ->
          open_file path;
          App_layout.reveal "edit";
          let pos = Int.min from (Jv.to_int (Jv.get (doc ()) "length")) in
          dispatch [| "selection", Jv.obj [| "anchor", Jv.of_int pos |]; "effects", scroll_into_view (Jv.of_int pos) |])
      ~store:conversation_store);
  App_settings.enable_ai ();
  refresh_buttons ();
  (* Open at first, as it was left since; not over the editor of a small
     screen (not on a first visit: the welcome, then the panel at the next
     one) *)
  panel.restore (Js.truthy (Config.get "FEEDBACK_URL")
                 && Js.truthy (Jv.get (Jv.call Jv.global "matchMedia" [| Jv.of_string "(min-width: 600px)" |]) "matches")
                 && not (Js.truthy ((Jv.of_bool !first_visit))))
