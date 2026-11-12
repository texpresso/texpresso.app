(* (A port of a section of the script of index.html.) *)

open Brr
open App

let ok = Sync.ok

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
        | Error msg -> Console.error [ Jv.of_string msg ]; bundle_list := None; None)
        (Prefetch.load_list ~delays:Prefetch.startup_delays ~list:(Jv.to_string (Jv.get bundle "list"))
           ~files:(Jv.to_string (Jv.get bundle "files")) ()) in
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
  Dom.set_prop el "hidden" (Jv.of_bool (count = 0));
  if count <> 0 then begin
    let files = Printf.sprintf "%d file%s" count (if count > 1 then "s" else "") in
    match name with
    | None ->
      Dom.set_text el (v ("↓ " ^ files));
      Dom.set_prop el "title" (Jv.of_string ("Downloading " ^ files ^ " ahead"))
    | Some name ->
      Dom.set_text el (v ("↓ " ^ name));
      Dom.set_prop el "title" (Jv.of_string ("Downloading " ^ name
                                             ^ (if count > 1 then Printf.sprintf " (%d files in all)" count else "")))
  end

(* A file of the project (or one whose name differs only by case), else of
   the bundle *)
let load name =
  let name = Jstr.to_string (Js.replace (Lazy.force leading_dots) ~by:"" (Jstr.v name)) in
  match project_file_nocase (Jstr.v name) with
  | Some path -> Fut.return (file path)
  | None -> Prefetch.get bundle_files name

let project_name () = (project ()).name

(* The preview detached: its pane (#preview, its bar and pages) moved to a
   window of its own (another screen, a projector), the editor alone here.
   The pane moves with its listeners; the stylesheets of the page are
   copied there and the theme follows. Its button, in the bar, puts it back,
   as closing the window does. Keys the pane does not take go to the page
   (its shortcuts). *)
module Detach = struct
  let win = ref Jv.null
  let home = ref None (* where the pane was: its parent, its next sibling *)
  let theme_observer = ref Jv.null

  let is_open () = Js.truthy !win && not (Js.truthy (Jv.get !win "closed"))

  let show_state () =
    let b = el "detach" in
    El.set_at (v "aria-pressed") (Some (v (if !preview_detached then "true" else "false"))) b;
    Dom.set_prop b "title" (Jv.of_string (if !preview_detached then "Put the preview back in this window"
                                          else "Detach the preview: in a window of its own (to move to another screen or a projector)"))

  let layout_changed () =
    App_layout.apply_layout ();
    Preview.moved (preview ());
    ignore (G.request_animation_frame (fun _ -> ignore (Jv.call (editor ()) "requestMeasure" [||])));
    show_state ()

  let attach () =
    if !preview_detached then begin
      preview_detached := false;
      if not (Jv.is_none !theme_observer) then ignore (Jv.call !theme_observer "disconnect" [||]);
      theme_observer := Jv.null;
      (match !home with
       | Some (parent, next) -> ignore (Jv.call parent "insertBefore" [| El.to_jv (el "preview"); next |])
       | None -> ());
      preview_document := Jv.null;
      let w = !win in
      win := Jv.null;
      layout_changed ();
      if Js.truthy w && not (Js.truthy (Jv.get w "closed")) then ignore (Jv.call w "close" [||])
    end

  let focus () = if is_open () then ignore (Jv.call !win "focus" [||])

  let detach () =
    let pane = el "preview" in
    let size k d = let x = Jv.to_int (Dom.get_prop pane k) in if x < 300 then d else x in
    let features = Printf.sprintf "popup,width=%d,height=%d" (size "clientWidth" 800) (size "clientHeight" 900) in
    let w = Jv.call Jv.global "open" [| Jv.of_string ""; Jv.of_string "texpresso-preview"; Jv.of_string features |] in
    if not (Js.truthy w) then notify (v "The preview window was blocked: allow pop-ups for this site.")
    else begin
      win := w;
      let doc = Jv.get w "document" and here = Jv.get Jv.global "document" in
      Jv.set doc "title" (Jv.of_jstr (Jstr.append (project_name ()) (v ": preview")));
      let head = Jv.get doc "head" in
      ignore (Jv.call head "replaceChildren" [||]);
      List.iter (fun node -> ignore (Jv.call head "append" [| Jv.call node "cloneNode" [| Jv.true' |] |]))
        (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from"
                              [| Jv.call here "querySelectorAll" [| Jv.of_string "head style, head link[rel=stylesheet], head link[rel=icon]" |] |]));
      (* The theme of the page *)
      let root = Jv.get here "documentElement" in
      let copy_theme () =
        Jv.set (Jv.get (Jv.get doc "documentElement") "dataset") "theme" (Jv.get (Jv.get root "dataset") "theme") in
      copy_theme ();
      theme_observer := Jv.new' (Jv.get Jv.global "MutationObserver") [| Jv.callback ~arity:1 (fun _ -> copy_theme (); Jv.undefined) |];
      ignore (Jv.call !theme_observer "observe" [| root; Jv.obj [| "attributes", Jv.true' |] |]);
      let body = Jv.get doc "body" in
      ignore (Jv.call body "replaceChildren" [||]);
      Jv.set body "className" (Jv.of_string "preview-window");
      (* (the layout first: the drawer button leaves the bar of the preview) *)
      preview_detached := true;
      App_layout.apply_layout ();
      home := Some (Jv.get (El.to_jv pane) "parentNode", Jv.get (El.to_jv pane) "nextSibling");
      ignore (Jv.call body "append" [| El.to_jv pane |]);
      preview_document := doc;
      layout_changed ();
      let listen ev f = ignore (Jv.call w "addEventListener" [| Jv.of_string ev; Jv.callback ~arity:1 (fun e -> f e; Jv.undefined) |]) in
      listen "pagehide" (fun _ -> if Jv.strict_equal !win w then attach ());
      listen "keydown" (fun e ->
          let target = Jv.get e "target" in
          let tag = Jv.to_string (Jv.get target "tagName") in
          if not (Js.truthy (Jv.get e "defaultPrevented")) && not (List.mem tag [ "INPUT"; "SELECT"; "TEXTAREA" ]) then begin
            let copy = Jv.new' (Jv.get Jv.global "KeyboardEvent")
                [| Jv.of_string "keydown";
                   Jv.obj (Array.map (fun k -> k, Jv.get e k)
                             [| "key"; "code"; "ctrlKey"; "shiftKey"; "altKey"; "metaKey"; "repeat" |]);
                |] in
            Jv.set copy "bubbles" Jv.true';
            ignore (Jv.call here "dispatchEvent" [| copy |]);
            if Js.truthy (Jv.get copy "defaultPrevented") then ignore (Jv.call e "preventDefault" [||])
          end);
      ignore (Jv.call (El.to_jv (el "pages")) "focus" [| Jv.obj [| "preventScroll", Jv.true' |] |])
    end

  let toggle () = if !preview_detached then attach () else detach ()
end

(* Links of the document (hyperref): web addresses open in a new tab, others
   go to their destination *)
let web_re = lazy (Js.re ~flags:"i" "^(https?|mailto|ftp):")
let follow_link (action : Xdv.action option) : unit Fut.or_error =
  match action with
  | None -> ok ()
  | Some (Uri uri) ->
    if Js.test (Lazy.force web_re) uri then
      ignore (Jv.call Jv.global "open" [| Jv.of_jstr uri; Jv.of_string "_blank"; Jv.of_string "noopener" |])
    else notify (Jstr.append (v "Link to ") uri);
    ok ()
  | Some (Dest dest) ->
    let viewer = viewer () in
    let index = Render.dest_page viewer dest in
    if index < 0 then begin notify (Jstr.append (v "Destination not found: ") dest); ok () end
    else
      Fut.map (fun r ->
          let y = match r with
            | Ok (page : Xdv.result) ->
              (match List.find_opt (fun (name, _) -> Js.Str.equal name dest) page.pdests with
               (* hyperref puts destinations a little above their material *)
               | Some (_, (d : Xdv.dest)) -> Float.max 0. (d.dy -. 10.)
               | None -> 0.)
            | Error _ -> 0. in
          Preview.goto_point (preview ()) index y;
          Ok ())
        (Render.layout viewer index)

(* (the theme's colors, as rgb(): those of the body) *)
let page_colors () =
  match !the_preview with
  | None -> () (* (not set up yet: set_colors comes with it) *)
  | Some preview ->
    let body = Jv.call Jv.global "getComputedStyle" [| El.to_jv (Document.body G.document) |] in
    let dark = is_dark () && Js.truthy (Jv.get (settings ()) "darkPages") in
    ignore (Preview.set_colors preview
              (if dark then Color.dark_palette (Jv.to_jstr (Jv.get body "backgroundColor")) (Jv.to_jstr (Jv.get body "color"))
               else None))

let setup () =
  let page_report = ref None in
  bundle_files.on_change <- Some (fun ~name ~count ->
      page_downloads.name <- name;
      page_downloads.count <- count;
      if Option.is_none !page_report then
        page_report := Some (G.request_animation_frame (fun _ -> page_report := None; show_downloads ())));
  let viewer = Render.create load in
  the_viewer := Some viewer;
  Dom.on' (el "detach") Ev.click (fun _ -> Detach.toggle ());
  focus_preview_window := Detach.focus;
  ignore (Ev.listen (Ev.Type.void (v "pagehide"))
            (fun _ -> if Detach.is_open () then ignore (Jv.call !Detach.win "close" [||]))
            (Window.as_target G.window));
  let zoom_select = el "zoom" and page_input = el "page-input" in
  let overlay () = Option.get !the_overlay in
  let preview = Preview.create (el "pages") viewer
      ~on_page:(fun current count ->
          if not (Jv.strict_equal (Jv.get (Jv.get (El.to_jv page_input) "ownerDocument") "activeElement") (El.to_jv page_input)) then
            Dom.set_prop page_input "value" (Jv.of_int (current + 1));
          Dom.set_prop (el "page-count") "textContent" (Jv.of_int count);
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
      ~on_zoom:(fun mode scale ->
          let mode = Preview.mode_js mode in
          let custom = Option.get (Dom.query zoom_select "option[value=custom]") in
          let options = Jv.to_list El.of_jv (Jv.call (Jv.get Jv.global "Array") "from" [| Dom.get_prop zoom_select "options" |]) in
          let known = List.find_opt (fun o -> o != custom && Jv.strict_equal (Dom.get_prop o "value") (Jv.of_jstr (str mode))) options in
          Dom.set_prop custom "hidden" (Jv.of_bool (Option.is_some known));
          Dom.set_text custom (Jstr.append (str (Jv.call (Jv.get Jv.global "Math") "round" [| Jv.of_float (scale *. 100.) |])) (v "%"));
          Dom.set_prop zoom_select "value" (match known with Some o -> Dom.get_prop o "value" | None -> Jv.of_string "custom");
          if not !App_slides.slides && not (Jv.strict_equal (Jv.get (project ()).meta "zoom") mode) then
            Project.set_meta (project ()) (Jv.obj [| "zoom", mode |]))
      ~on_link:(fun a -> ignore (Sync.guard (fun () -> follow_link a))) in
  the_preview := Some preview;
  page_colors ();
  let editor_state () = Jv.get (editor ()) "state" in
  let overlay = Overlay.create preview viewer
      ~tags:(fun () -> if App_tags.show_cursor () then App_index.tag_index () else None)
      ~path:open_path
      ~doc:(fun () ->
          if Option.is_none (open_path ()) || Js.truthy (Dom.get_prop (el "source") "hidden") then Jv.null
          else Jv.get (editor_state ()) "doc")
      ~head:(fun () -> Jv.to_int (Jv.get (Jv.get (Jv.get (editor_state ()) "selection") "main") "head"))
      ~version_of:(fun bytes ->
          let v = Jv.call (text_version_of) "get" [| Tarray.to_jv bytes |] in
          if Jv.is_none v then None else Some (Jv.to_int v))
      ~enabled:(fun () -> let p = Jv.get (settings ()) "predict" in Jv.is_none p || Js.truthy p) in
  the_overlay := Some overlay;
  let zoom = Jv.get (project ()).meta "zoom" in
  if Js.truthy zoom then Preview.set_mode preview (Preview.mode_of zoom)
