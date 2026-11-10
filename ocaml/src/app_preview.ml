(* Preview: the viewer of the document (render.ml), whose files are those of
   the project, else of the bundle (downloaded ahead: prefetch.ml), the
   pages in the preview (preview.ml), the overlay of the edits not compiled
   yet (overlay.ml), the downloads shown next to the status mark, the links
   of the document, and the slide window.

   The viewer, the preview and the overlay are those of App (the_viewer,
   the_preview, the_overlay).

   (A port of a section of the script of index.html.) *)

open Brr
open App

let ( let* ) = Sync.( let* )
let ok = Sync.ok

let cons m name = Jv.get m name
let leading_dots = lazy (Js.re {|^(?:\.\/+)+|})

(* The project file with this name, or one whose name differs only by case
   (the engine falls back to it, see open_reader in engine/src/rmain.c) *)
let project_file_nocase name =
  if has_file name then Some name
  else
    let lower = Js.Str.lower name in
    List.find_opt (fun p -> Jstr.equal (Js.Str.lower p) lower)
      (Jv.to_list Jv.to_jstr (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.call (files ()) "keys" [||] |]))

(* The list of the bundle, loaded again at the next file if it could not
   be: a promise *)
let bundle_list = ref None
let list_of_bundle () =
  match !bundle_list with
  | Some p -> p
  | None ->
    let prefetch = Prefetch.exports in
    let p = Jv.apply (cons prefetch "loadList") [| get "bundle"; cons prefetch "STARTUP_DELAYS" |] in
    let p = Jv.call p "catch" [| Jv.callback ~arity:1 (fun err ->
        Console.error [ err ];
        bundle_list := None;
        Jv.null) |] in
    bundle_list := Some p;
    p

(* Bundle files of the renderer: downloaded ahead when the worker says they
   will be needed *)
let bundle_files = lazy (
  let prefetch = Prefetch.exports in
  Jv.new' (cons prefetch "Prefetcher") [| Jv.callback ~arity:1 (fun name ->
      Fut.to_promise ~ok:Fun.id (Sync.guard (fun () ->
          let* list = Sync.await_js (list_of_bundle ()) in
          if Jv.is_none list || not (Jv.to_bool (Jv.call list "has" [| name |])) then ok Jv.null
          else
            let url = Jv.apply (cons prefetch "fileUrl") [| list; name |] in
            let* got = Sync.await_js (Jv.apply (cons prefetch "fetchRetrying") [| url; Jv.get list "hashed" |]) in
            ok (Jv.get got "data")))); Jv.of_int 6 |])

(* Bundle files downloading, next to the status mark: those of the worker
   and of the renderer. The file waited for, or how many. *)
let downloads = lazy (
  let state () = Jv.obj [| "name", Jv.null; "count", Jv.of_int 0 |] in
  Jv.obj [| "worker", state (); "page", state () |])

let show_downloads () =
  let d = Lazy.force downloads in
  let worker = Jv.get d "worker" and page = Jv.get d "page" in
  let count = Jv.to_int (Jv.get worker "count") + Jv.to_int (Jv.get page "count") in
  let name = let n = Jv.get worker "name" in if Jv.is_none n then Jv.get page "name" else n in
  let el = el "downloads" in
  Dom.set_prop el "hidden" (Jv.of_bool (count = 0));
  if count <> 0 then begin
    let files = Printf.sprintf "%d file%s" count (if count > 1 then "s" else "") in
    if Jv.is_none name then begin
      Dom.set_text el (v ("↓ " ^ files));
      Dom.set_prop el "title" (Jv.of_string ("Downloading " ^ files ^ " ahead"))
    end else begin
      Dom.set_text el (Jstr.append (v "↓ ") (str name));
      Dom.set_prop el "title" (Jv.of_jstr (Jstr.concat [ v "Downloading "; str name;
                                                        (if count > 1 then v (Printf.sprintf " (%d files in all)" count) else Jstr.empty) ]))
    end
  end

let load_file name =
  let name = Js.replace (Lazy.force leading_dots) ~by:"" name in
  match project_file_nocase name with
  | Some path -> Jv.call (Jv.get Jv.global "Promise") "resolve" [| file path |]
  | None -> Jv.call (Lazy.force bundle_files) "get" [| Jv.of_jstr name |]

let load name =
  Fut.map (function Ok b when Js.truthy b -> Some (Tarray.of_jv b) | _ -> None) (Js.await_js (load_file (Jstr.v name)))

let current () = (preview ()).current
let project_name () = (project_ml ()).name

(* The slide window: the page shown in the preview, drawn to fit a window of
   its own (on a projector, while the editor stays here). Keys move between
   slides as in the preview. *)
module Slide_window = struct
  type t = {
    mutable win : Jv.t; (* null *)
    mutable canvas : Jv.t;
    mutable index : int;
    mutable busy : bool;
    mutable again : bool;
    mutable waiting : bool;
  }

  let t = { win = Jv.null; canvas = Jv.null; index = -1; busy = false; again = false; waiting = false }

  let is_open () = Js.truthy t.win && not (Js.truthy (Jv.get t.win "closed"))

  let rec draw () : unit Fut.t =
    if not (is_open ()) then Fut.return ()
    else if t.busy then begin t.again <- true; Fut.return () end
    else begin
      t.busy <- true;
      let rec loop () : unit Fut.or_error =
        t.again <- false;
        let win = t.win and index = current () in
        let pages = (viewer ()).doc.pages in
        (* (not output yet, as TeX runs again: the preview shows the page of
           the last run) *)
        t.waiting <- not (index >= 0 && index < Array.length pages);
        if t.waiting then ok ()
        else if not (Js.truthy (Jv.get win "innerWidth")) || not (Js.truthy (Jv.get win "innerHeight")) then begin
          (* (a window just opened may have no size yet) *)
          ignore (G.set_timeout ~ms:100 (fun () -> ignore (draw ())));
          ok ()
        end else begin
          let { Xdv.width; height } = pages.(index).size in
          let f k = Jv.to_float (Jv.get win k) in
          let scale = Float.min (f "innerWidth" /. width) (f "innerHeight" /. height) in
          let dpr = let d = Jv.get win "devicePixelRatio" in if Jv.is_none d then 1. else Jv.to_float d in
          let round x = Jv.to_float (Jv.call (Jv.get Jv.global "Math") "round" [| Jv.of_float x |]) in
          let cw = Float.floor (width *. scale) and ch = Float.floor (height *. scale) in
          let pixels = round (cw *. dpr), round (ch *. dpr) in
          let* _ = Fut.map (function Ok r -> Ok r | Error e -> Error (Jv.Error.v (Jstr.v (Printexc.to_string e))))
              (Render.render_page ~pixels (viewer ()) index t.canvas) in
          let style = Jv.get t.canvas "style" in
          Jv.set style "width" (Jv.of_string (Dom.px cw));
          Jv.set style "height" (Jv.of_string (Dom.px ch));
          t.index <- index;
          Jv.set (Jv.get win "document") "title"
            (Jv.of_jstr (Jstr.concat [ project_name (); v (Printf.sprintf ": slide %d / %d" (index + 1)
                                                               (Preview.count (preview ()))) ]));
          if t.again && is_open () then loop () else ok ()
        end in
      Fut.map (fun r ->
          (match r with Error err -> Console.error [ Jv.of_string "slide window:"; Jv.of_error err ] | Ok () -> ());
          t.busy <- false) (Sync.guard loop)
    end

  let fullscreen () =
    let doc = Jv.get t.win "document" in
    if Js.truthy (Jv.get doc "fullscreenElement") then ignore (Jv.call doc "exitFullscreen" [||])
    else begin
      let root = Jv.get doc "documentElement" in
      if not (Jv.is_none (Jv.get root "requestFullscreen")) then
        ignore (Jv.call (Jv.call root "requestFullscreen" [||]) "catch" [| Jv.callback ~arity:1 (fun _ -> Jv.undefined) |])
    end

  let closed () =
    if not (is_open ()) then begin
      t.win <- Jv.null;
      t.canvas <- Jv.null;
      El.set_at (v "aria-pressed") (Some (v "false")) (el "slide-window");
      Dom.set_prop (el "slide-window") "hidden" (Jv.of_bool (not !App_slides.slides))
    end

  (* The page shown in the preview, if it is not there yet *)
  let show () = if is_open () && current () <> t.index then ignore (draw ())
  (* The preview drew index again (the output changed) *)
  let drawn index = if is_open () && index = t.index then ignore (draw ())
  (* More of the output: the page can be drawn now, if it waited *)
  let updated () = if is_open () && t.waiting then ignore (draw ())

  let toggle () =
    if is_open () then ignore (Jv.call t.win "close" [||])
    else begin
      let win = Jv.call Jv.global "open" [| Jv.of_string ""; Jv.of_string "texpresso-slides"; Jv.of_string "popup,width=960,height=600" |] in
      if not (Js.truthy win) then notify (v "The slide window was blocked: allow pop-ups for this site.")
      else begin
        t.win <- win;
        let doc = Jv.get win "document" in
        Jv.set doc "title" (Jv.of_jstr (Jstr.append (project_name ()) (v ": slides")));
        ignore (Jv.call (Jv.get doc "body") "replaceChildren" [||]);
        let style = Jv.call doc "createElement" [| Jv.of_string "style" |] in
        Jv.set style "textContent" (Jv.of_string
                                      ("html, body { margin: 0; height: 100%; background: #000; overflow: hidden; cursor: default; }"
                                       ^ " body { display: flex; align-items: center; justify-content: center; }"
                                       ^ " canvas { display: block; background: #fff; }"));
        ignore (Jv.call (Jv.get doc "head") "append" [| style |]);
        t.canvas <- Jv.call doc "createElement" [| Jv.of_string "canvas" |];
        ignore (Jv.call (Jv.get doc "body") "append" [| t.canvas |]);
        t.index <- -1;
        let listen ev f = ignore (Jv.call win "addEventListener" [| Jv.of_string ev; Jv.callback ~arity:1 (fun e -> f e; Jv.undefined) |]) in
        listen "resize" (fun _ -> ignore (draw ()));
        listen "keydown" (fun e ->
            let key = Jv.get e "key" in
            if Jv.strict_equal key (Jv.of_string "f") || Jv.strict_equal key (Jv.of_string "F") then fullscreen ()
            else App_slides.slide_key (Ev.of_jv e));
        listen "dblclick" (fun _ -> fullscreen ());
        listen "pagehide" (fun _ -> ignore (Jv.call Jv.global "setTimeout" [| Jv.callback ~arity:1 (fun _ -> closed (); Jv.undefined) |]));
        El.set_at (v "aria-pressed") (Some (v "true")) (el "slide-window");
        Dom.set_prop (el "slide-window") "hidden" Jv.false';
        show ()
      end
    end

  let to_js () =
    let o = Jv.obj [|
        "toggle", Jv.callback ~arity:1 (fun _ -> toggle (); Jv.undefined);
        "show", Jv.callback ~arity:1 (fun _ -> show (); Jv.undefined);
        "drawn", Jv.callback ~arity:1 (fun i -> drawn (Jv.to_int i); Jv.undefined);
        "updated", Jv.callback ~arity:1 (fun _ -> updated (); Jv.undefined);
        "draw", Jv.callback ~arity:1 (fun _ -> Fut.to_promise ~ok:(fun () -> Jv.undefined) (Fut.map (fun () -> Ok ()) (draw ())));
      |] in
    Js.getter o "open" (fun () -> Jv.of_bool (is_open ()));
    o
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
              (match List.find_opt (fun (name, _) -> Jstr.equal name dest) page.pdests with
               (* hyperref puts destinations a little above their material *)
               | Some (_, (d : Xdv.dest)) -> Float.max 0. (d.dy -. 10.)
               | None -> 0.)
            | Error _ -> 0. in
          Preview.goto_point (preview ()) index y;
          Ok ())
        (Render.layout viewer index)

(* (the theme's colors, as rgb(): those of the body) *)
let page_colors () =
  let body = Jv.call Jv.global "getComputedStyle" [| El.to_jv (Document.body G.document) |] in
  let dark = Js.truthy (call "isDark" [||]) && Js.truthy (Jv.get (settings ()) "darkPages") in
  ignore (Preview.set_colors (preview ())
            (if dark then Color.dark_palette (Jv.to_jstr (Jv.get body "backgroundColor")) (Jv.to_jstr (Jv.get body "color"))
             else None))

let setup () =
  let page_report = ref None in
  Jv.set (Lazy.force bundle_files) "onChange" (Jv.callback ~arity:1 (fun state ->
      Jv.set (Lazy.force downloads) "page" state;
      if !page_report = None then
        page_report := Some (G.request_animation_frame (fun _ -> page_report := None; show_downloads ()));
      Jv.undefined));
  let viewer = Render.create load in
  the_viewer := Some viewer;
  Dom.on' (el "slide-window") Ev.click (fun _ -> Slide_window.toggle ());
  ignore (Ev.listen (Ev.Type.void (v "pagehide"))
            (fun _ -> if Slide_window.is_open () then ignore (Jv.call Slide_window.t.win "close" [||]))
            (Window.as_target G.window));
  let zoom_select = el "zoom" and page_input = el "page-input" in
  Jv.set !js "pageColors" (Jv.callback ~arity:1 (fun _ -> page_colors (); Jv.undefined));
  let overlay () = Option.get !the_overlay in
  let preview = Preview.create (el "pages") viewer
      ~on_page:(fun current count ->
          if not (Jv.strict_equal (Jv.get (Jv.get Jv.global "document") "activeElement") (El.to_jv page_input)) then
            Dom.set_prop page_input "value" (Jv.of_int (current + 1));
          Dom.set_prop (el "page-count") "textContent" (Jv.of_int count);
          ignore (call "sendView" [||]);
          Slide_window.show ())
      ~on_draw:(fun index page ->
          if Jv.strict_equal (Jv.of_int index) (get "waitingDraw") then ignore (call "drawnPage" [||]);
          (* The caret moves with the page drawn *)
          Option.iter (fun page ->
              Slide_window.drawn index;
              App_index.drawn_glyphs index page;
              if App_tags.show_cursor () && App_index.tag_index () <> None then App_tags.mark_cursor ();
              Overlay.drawn (overlay ()) index page;
              Overlay.update (overlay ()))
            page)
      ~on_zoom:(fun mode scale ->
          let mode = Preview.mode_js mode in
          let custom = Option.get (Dom.query zoom_select "option[value=custom]") in
          let options = Jv.to_list El.of_jv (Jv.call (Jv.get Jv.global "Array") "from" [| Dom.get_prop zoom_select "options" |]) in
          let known = List.find_opt (fun o -> o != custom && Jv.strict_equal (Dom.get_prop o "value") (Jv.of_jstr (str mode))) options in
          Dom.set_prop custom "hidden" (Jv.of_bool (known <> None));
          Dom.set_text custom (Jstr.append (str (Jv.call (Jv.get Jv.global "Math") "round" [| Jv.of_float (scale *. 100.) |])) (v "%"));
          Dom.set_prop zoom_select "value" (match known with Some o -> Dom.get_prop o "value" | None -> Jv.of_string "custom");
          if not !App_slides.slides && not (Jv.strict_equal (Jv.get (Jv.get (project ()) "meta") "zoom") mode) then
            ignore (Jv.call (project ()) "setMeta" [| Jv.obj [| "zoom", mode |] |]))
      ~on_link:(fun a -> ignore (Sync.guard (fun () -> follow_link a))) in
  the_preview := Some preview;
  page_colors ();
  let editor_state () = Jv.get (editor ()) "state" in
  let overlay = Overlay.create preview viewer
      ~tags:(fun () -> if App_tags.show_cursor () then App_index.tag_index () else None)
      ~path:(fun () -> let p = get "openPath" in if Js.truthy p then Some (Jv.to_jstr p) else None)
      ~doc:(fun () ->
          let p = get "openPath" in
          if not (Js.truthy p) then p
          else if Js.truthy (Dom.get_prop (el "source") "hidden") then Jv.null
          else Jv.get (editor_state ()) "doc")
      ~head:(fun () -> Jv.to_int (Jv.get (Jv.get (Jv.get (editor_state ()) "selection") "main") "head"))
      ~version_of:(fun bytes ->
          let v = Jv.call (get "textVersionOf") "get" [| Tarray.to_jv bytes |] in
          if Jv.is_none v then None else Some (Jv.to_int v))
      ~enabled:(fun () -> let p = Jv.get (settings ()) "predict" in Jv.is_none p || Js.truthy p) in
  the_overlay := Some overlay;
  let zoom = Jv.get (Jv.get (project ()) "meta") "zoom" in
  if Js.truthy zoom then preview.mode <- Preview.mode_of zoom;
  Jv.obj [| "slideWindow", Slide_window.to_js ();
            "bundleFiles", Lazy.force bundle_files; "downloads", Lazy.force downloads |]

let exports =
  Jv.obj [|
    "setup", Jv.callback ~arity:1 (fun _ -> setup ());
    "listOfBundle", Jv.callback ~arity:1 (fun _ -> list_of_bundle ());
    "showDownloads", Jv.callback ~arity:1 (fun _ -> show_downloads (); Jv.undefined);
  |]
