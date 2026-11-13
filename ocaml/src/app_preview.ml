(* (A port of a section of the script of index.html.) *)

open Brr
open App

let leading_dots = lazy (Js.re {|^(?:\.\/+)+|})

(* The project file with this name, or one whose name differs only by case
   (the engine falls back to it, see open_reader in engine/src/rmain.c) *)
let project_file_nocase name =
  if has_file name then Some name
  else
    let lower = Js.Str.lower name in
    List.find_opt (fun p -> Js.Str.equal (Js.Str.lower p) lower)
      (Project.keys (project ()))

(* The list of the bundle (None: it could not be loaded, tried again at the
   next file) *)
let bundle_list = ref None
let list_of_bundle () =
  match !bundle_list with
  | Some f -> f
  | None ->
    let bundle = (bundle ()) in
    let f = Fut.map (function
        | Ok list -> Some list
        | Error msg -> Console.error [ Jstr.v msg ]; bundle_list := None; None)
        (Prefetch.load_list ~delays:Prefetch.startup_delays ~list:bundle.list
           ~files:bundle.files ()) in
    bundle_list := Some f;
    f

(* The names of the files of the bundle *)
let bundle_names () =
  Fut.map (function Some (list : Prefetch.list) -> list.names | None -> [||]) (list_of_bundle ())

(* Bundle files of the renderer: downloaded ahead when the worker says they
   will be needed *)
let bundle_files = Prefetch.create ~jobs:6 (fun name _ ->
    Fut.bind (list_of_bundle ()) (function
        | Some (list : Prefetch.list) when Js.Strings.mem list.folders name ->
          Fut.map (fun { Prefetch.data; _ } -> Ok data)
            (Prefetch.fetch_retrying ~hashed:list.hashed (Prefetch.file_url list name))
        | _ -> Fut.return (Ok None)))

(* Bundle files downloading, next to the status mark: those of the worker
   and of the renderer. The file waited for, or how many. *)
type downloads = { mutable name : string option; mutable count : int }
let worker_downloads = { name = None; count = 0 }
let page_downloads = { name = None; count = 0 }

let show_downloads () =
  let count = worker_downloads.count + page_downloads.count in
  let name = match worker_downloads.name with Some _ as n -> n | None -> page_downloads.name in
  let el = el "downloads" in
  El.set_prop El.Prop.hidden (count = 0) el;
  if count <> 0 then begin
    let files = Printf.sprintf "%d file%s" count (if count > 1 then "s" else "") in
    match name with
    | None ->
      Dom.set_text el (v ("↓ " ^ files));
      El.set_prop El.Prop.title (v ("Downloading " ^ files ^ " ahead")) el
    | Some name ->
      Dom.set_text el (v ("↓ " ^ name));
      El.set_prop El.Prop.title (v ("Downloading " ^ name
                                    ^ (if count > 1 then Printf.sprintf " (%d files in all)" count else ""))) el
  end

(* A file of the project (or one whose name differs only by case), else of
   the bundle *)
let load name =
  let name = Jstr.to_string (Js.replace (Lazy.force leading_dots) ~by:"" (Jstr.v name)) in
  match project_file_nocase (Jstr.v name) with
  | Some path -> Fut.return (file path)
  | None -> Prefetch.get bundle_files name

let project_name () = Project.name (project ())

(* The preview detached: its pane (#preview, its bar and pages) moved to a
   window of its own (another screen, a projector), the editor alone here.
   The pane moves with its listeners; the stylesheets of the page are
   copied there and the theme follows. Its button, in the bar, puts it back,
   as closing the window does, or another choice of Edit · Both · PDF ·
   Window (app_layout.ml). Keys the pane does not take go to the page
   (its shortcuts); typing goes to the editor (App_tags.type_key). *)
module Detach = struct
  let win : Window.t option ref = ref None
  let home = ref None (* where the pane was: its parent, its next sibling *)
  let theme_observer = ref Dom_views.no_observer

  let is_open () = match !win with Some w -> not (Window.closed w) | None -> false

  (* (its button, in the bar there, puts it back) *)
  let show_state () =
    El.set_at (v "aria-pressed") (Some (v (if !preview_detached then "true" else "false"))) (el "detach")

  let layout_changed () =
    App_layout.apply_layout ();
    Preview.moved (preview ());
    ignore (G.request_animation_frame (fun _ -> Cm.request_measure (editor ())));
    show_state ()

  let attach () =
    if !preview_detached then begin
      preview_detached := false;
      Dom_views.disconnect !theme_observer;
      theme_observer := Dom_views.no_observer;
      Option.iter (fun place -> Dom_views.put_back place (el "preview")) !home;
      preview_document := None;
      let w = !win in
      win := None;
      layout_changed ();
      match w with Some w when not (Window.closed w) -> Window.close w | _ -> ()
    end

  let focus () = if is_open () then Option.iter Dom_views.focus_window !win

  (* Back to the editor (#focus-editor): a click on the pages brings the
     window of the editor forward (input methods and dead keys need its
     focus); this browser keeps the choice *)
  let back_key = "texpresso.previewBackToEditor"
  let back () = match Local_storage.get_item back_key with Some s -> not (Js.Str.equal s (v "off")) | None -> true
  let show_back () = El.set_at (v "aria-pressed") (Some (v (if back () then "true" else "false"))) (el "focus-editor")
  let to_editor () =
    Dom_views.focus_window G.window;
    Cm.View.focus (editor ())

  let detach () =
    let pane = el "preview" in
    let size k d = let x = int_of_float (k pane) in if x < 300 then d else x in
    let features = Printf.sprintf "popup,width=%d,height=%d" (size El.inner_w 800) (size El.inner_h 900) in
    match Window.open' ~features:(v features) ~name:(v "texpresso-preview") G.window Jstr.empty with
    | None -> notify (v "The preview window was blocked: allow pop-ups for this site.")
    | Some w ->
      win := Some w;
      let doc = Dom_views.window_document w and here = G.document in
      Document.set_title doc (Jstr.append (project_name ()) (v ": preview"));
      let head = Document.head doc in
      El.set_children head [];
      El.append_children head
        (List.map Dom_views.clone
           (Dom.query_all (Document.root here) "head style, head link[rel=stylesheet], head link[rel=icon]"));
      (* The theme of the page (dataset.theme, as JavaScript copies it:
         "undefined" when there is none) *)
      let root = Document.root here in
      let theme = v "data-theme" in
      let copy_theme () =
        El.set_at theme (Some (Option.value ~default:(v "undefined") (El.at theme root))) (Document.root doc) in
      copy_theme ();
      theme_observer := Dom_views.observe_attributes root copy_theme;
      let body = Document.body doc in
      El.set_children body [];
      El.set_at At.Name.class' (Some (v "preview-window")) body;
      (* (the layout first: the drawer button leaves the bar of the preview) *)
      preview_detached := true;
      App_layout.apply_layout ();
      home := Some (Dom_views.place pane);
      El.append_children body [ pane ];
      preview_document := Some doc;
      layout_changed ();
      let listen ty f = ignore (Ev.listen ty f (Window.as_target w)) in
      listen (Ev.Type.void (v "pagehide")) (fun _ -> match !win with Some w' when w' == w -> attach () | _ -> ());
      listen Ev.keydown (fun e ->
          let tag = match Dom.target e with Some t -> Jstr.to_string (El.tag_name t) | None -> "" in
          if not (Ev.default_prevented e) && not (List.exists (String.equal tag) [ "input"; "select"; "textarea" ]) then
            (* typed in the editor, as there (the browser keeps this window
               focused); the other keys, to the page *)
            if App_tags.type_key (Ev.as_type e) || Dom_views.redispatch_key e here then Ev.prevent_default e);
      show_back ();
      Page_dom.focus ~prevent_scroll:true (el "pages")

  let toggle () = if !preview_detached then attach () else detach ()
end

(* Links of the document (hyperref): web addresses open in a new tab, others
   go to their destination *)
let follow_link action : unit Fut.or_error =
  Fut.map Result.ok
    (Page_bar.follow_link (preview ()) ~notify
       ~open_uri:(fun uri -> ignore (Window.open' ~name:(v "_blank") ~features:(v "noopener") G.window uri))
       action)

(* (the theme's colors, as rgb(): those of the body) *)
let page_colors () =
  match !the_preview with
  | None -> () (* (not set up yet: set_colors comes with it) *)
  | Some preview ->
    let body = Document.body G.document in
    let dark = is_dark () && Settings.get (settings ()) Settings.dark_pages in
    ignore (Preview.set_colors preview
              (if dark then Color.dark_palette (El.computed_style El.Style.background_color body) (El.computed_style El.Style.color body)
               else None))

let setup () =
  let page_report = ref None in
  Prefetch.on_change bundle_files (fun ~name ~count ->
      page_downloads.name <- name;
      page_downloads.count <- count;
      if Option.is_none !page_report then
        page_report := Some (G.request_animation_frame (fun _ -> page_report := None; show_downloads ())));
  let viewer = Render.create load in
  the_viewer := Some viewer;
  Dom.on' (el "detach") Ev.click (fun _ -> Detach.toggle ());
  (* (in the window, after the click is handled: the caret placed) *)
  Dom.on' (el "pages") Ev.pointerup (fun _ ->
      if !preview_detached && Detach.back () then ignore (G.set_timeout ~ms:0 Detach.to_editor));
  Dom.on' (el "focus-editor") Ev.click (fun _ ->
      let on = not (Detach.back ()) in
      Local_storage.set_item Detach.back_key (v (if on then "on" else "off"));
      Detach.show_back ();
      if on then Detach.to_editor ());
  focus_preview_window := Detach.focus;
  detach_preview := (fun on -> if on then Detach.detach () else Detach.attach ());
  ignore (Ev.listen (Ev.Type.void (v "pagehide"))
            (fun _ -> if Detach.is_open () then Option.iter Window.close !Detach.win)
            (Window.as_target G.window));
  let bar = Page_bar.of_ids el in
  let overlay () = Option.get !the_overlay in
  let preview = Preview.create (el "pages") viewer
      ~on_page:(fun current count ->
          Page_bar.show_page bar current count;
          hooks.send_view ())
      ~on_draw:(fun index page ->
          if index = !waiting_draw then hooks.drawn_page ();
          (* The caret moves with the page drawn *)
          Option.iter (fun page ->
              App_index.drawn_glyphs index page;
              if App_tags.show_cursor () && Option.is_some (App_index.tag_index ()) then App_tags.mark_cursor ();
              Overlay.drawn (overlay ()) index page;
              Overlay.update (overlay ()))
            page)
      ~on_zoom:(fun m scale ->
          Page_bar.show_zoom bar m scale;
          let zoom = mode_zoom m in
          if not !App_slides.slides
          && not (match (Project.meta (project ())).zoom with Some z -> same_zoom z zoom | None -> false) then
            Project.set_meta (project ()) [ Zoom zoom ])
      ~on_link:(fun a -> ignore (Fut_result.guard (fun () -> follow_link a))) in
  the_preview := Some preview;
  Page_bar.attach (fun () -> preview) bar;
  page_colors ();
  let editor_state () = Cm.View.state (editor ()) in
  let overlay = Overlay.create preview viewer
      ~tags:(fun () -> if App_tags.show_cursor () then App_index.tag_index () else None)
      ~path:open_path
      ~doc:(fun () ->
          if Option.is_none (open_path ()) || El.prop El.Prop.hidden (el "source") then None
          else Some (Cm.State.doc (editor_state ())))
      ~head:(fun () -> Cm.Selection.head (Cm.Selection.main (Cm.State.selection (editor_state ()))))
      ~version_of:(fun bytes ->
          Weak_map.find_opt text_version_of bytes)
      ~enabled:(fun () -> Settings.get (settings ()) Settings.predict)
      ~justify:(fun () -> Settings.get (settings ()) Settings.justify) in
  the_overlay := Some overlay;
  (match (Project.meta (project ())).zoom with
   | Some (Zoom_name s) when not (Jstr.is_empty s) -> Preview.set_mode preview (zoom_mode (Zoom_name s))
   | Some (Zoom_scale x) when x <> 0. && not (Float.is_nan x) -> Preview.set_mode preview (Scale x)
   | _ -> ())
