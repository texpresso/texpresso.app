(* Preview: the viewer of the document (render.ml), whose files are those of
   the project, else of the bundle (downloaded ahead: prefetch.ml), the
   pages in the preview (preview.ml), the overlay of the edits not compiled
   yet (overlay.ml), the downloads shown next to the status mark, the links
   of the document, and the slide window.

   The viewer, the preview, the overlay and the prefetcher are their
   objects of JavaScript (made by their constructors), for the rest of the
   script.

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

let viewer = lazy (Jv.new' (cons Render.exports "XdvViewer") [| Jv.callback ~arity:1 (fun n -> load_file (Jv.to_jstr n)) |])

let preview_js : Jv.t option ref = ref None
let preview () = Option.get !preview_js
let current () = Jv.to_int (Jv.get (preview ()) "current")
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
        let page = Jv.Jarray.get (Jv.get (Jv.get (Lazy.force viewer) "doc") "pages") index in
        (* (not output yet, as TeX runs again: the preview shows the page of
           the last run) *)
        t.waiting <- not (Js.truthy page);
        if not (Js.truthy page) then ok ()
        else if not (Js.truthy (Jv.get win "innerWidth")) || not (Js.truthy (Jv.get win "innerHeight")) then begin
          (* (a window just opened may have no size yet) *)
          ignore (G.set_timeout ~ms:100 (fun () -> ignore (draw ())));
          ok ()
        end else begin
          let size = Jv.get page "size" in
          let width = Jv.to_float (Jv.get size "width") and height = Jv.to_float (Jv.get size "height") in
          let f k = Jv.to_float (Jv.get win k) in
          let scale = Float.min (f "innerWidth" /. width) (f "innerHeight" /. height) in
          let dpr = let d = Jv.get win "devicePixelRatio" in if Jv.is_none d then 1. else Jv.to_float d in
          let round x = Jv.to_float (Jv.call (Jv.get Jv.global "Math") "round" [| Jv.of_float x |]) in
          let cw = Float.floor (width *. scale) and ch = Float.floor (height *. scale) in
          let pixels = Jv.obj [| "width", Jv.of_float (round (cw *. dpr)); "height", Jv.of_float (round (ch *. dpr)) |] in
          let* _ = Sync.await_js (Jv.call (Lazy.force viewer) "renderPage" [| Jv.of_int index; t.canvas; Jv.of_int 1; pixels |]) in
          let style = Jv.get t.canvas "style" in
          Jv.set style "width" (Jv.of_string (Dom.px cw));
          Jv.set style "height" (Jv.of_string (Dom.px ch));
          t.index <- index;
          Jv.set (Jv.get win "document") "title"
            (Jv.of_jstr (Jstr.concat [ project_name (); v (Printf.sprintf ": slide %d / %d" (index + 1)
                                                               (Jv.to_int (Jv.get (preview ()) "count"))) ]));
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
let follow_link action : unit Fut.or_error =
  let uri = Jv.get action "uri" in
  if Js.truthy uri then begin
    if Js.test (Lazy.force web_re) (str uri) then
      ignore (Jv.call Jv.global "open" [| uri; Jv.of_string "_blank"; Jv.of_string "noopener" |])
    else notify (Jstr.append (v "Link to ") (str uri));
    ok ()
  end else begin
    let dest = Jv.get action "dest" in
    let viewer = Lazy.force viewer in
    let index = Jv.to_int (Jv.call viewer "destPage" [| dest |]) in
    if index < 0 then begin notify (Jstr.append (v "Destination not found: ") (str dest)); ok () end
    else
      let* page = Sync.await_js (Jv.call viewer "layout" [| Jv.of_int index |]) in
      let d = Jv.call (Jv.get page "dests") "get" [| dest |] in
      (* hyperref puts destinations a little above their material *)
      ignore (Jv.call (preview ()) "gotoPoint"
                [| Jv.of_int index; Jv.of_float (if Js.truthy d then Float.max 0. (Jv.to_float (Jv.get d "y") -. 10.) else 0.) |]);
      ok ()
  end

(* (the theme's colors, as rgb(): those of the body) *)
let page_colors () =
  let body = Jv.call Jv.global "getComputedStyle" [| El.to_jv (Document.body G.document) |] in
  let dark = Js.truthy (call "isDark" [||]) && Js.truthy (Jv.get (settings ()) "darkPages") in
  ignore (Jv.call (preview ()) "setColors"
            [| if dark then Jv.apply (cons Color.exports "darkPalette") [| Jv.get body "backgroundColor"; Jv.get body "color" |]
               else Jv.null |])

let setup () =
  let page_report = ref None in
  Jv.set (Lazy.force bundle_files) "onChange" (Jv.callback ~arity:1 (fun state ->
      Jv.set (Lazy.force downloads) "page" state;
      if !page_report = None then
        page_report := Some (G.request_animation_frame (fun _ -> page_report := None; show_downloads ()));
      Jv.undefined));
  let viewer = Lazy.force viewer in
  Dom.on' (el "slide-window") Ev.click (fun _ -> Slide_window.toggle ());
  ignore (Ev.listen (Ev.Type.void (v "pagehide"))
            (fun _ -> if Slide_window.is_open () then ignore (Jv.call Slide_window.t.win "close" [||]))
            (Window.as_target G.window));
  let zoom_select = el "zoom" and page_input = el "page-input" in
  Jv.set !js "pageColors" (Jv.callback ~arity:1 (fun _ -> page_colors (); Jv.undefined));
  let overlay () = get "overlay" in
  let preview = Jv.new' (cons Preview.exports "Preview") [| El.to_jv (el "pages"); viewer; Jv.obj [|
      "onPage", Jv.callback ~arity:2 (fun current count ->
          if not (Jv.strict_equal (Jv.get (Jv.get Jv.global "document") "activeElement") (El.to_jv page_input)) then
            Dom.set_prop page_input "value" (Jv.of_int (Jv.to_int current + 1));
          Dom.set_prop (el "page-count") "textContent" count;
          ignore (call "sendView" [||]);
          Slide_window.show ();
          Jv.undefined);
      "onDraw", Jv.callback ~arity:2 (fun index page ->
          if Jv.strict_equal index (get "waitingDraw") then ignore (call "drawnPage" [||]);
          if Js.truthy page then Slide_window.drawn (Jv.to_int index);
          (* The caret moves with the page drawn *)
          if Js.truthy page then begin
            ignore (call "drawnGlyphs" [| index; page |]);
            if Js.truthy (call "showCursor" [||]) && Js.truthy (tag_index ()) then ignore (call "markCursor" [||]);
            ignore (Jv.call (overlay ()) "drawn" [| index; page |]);
            ignore (Jv.call (overlay ()) "update" [||])
          end;
          Jv.undefined);
      "onZoom", Jv.callback ~arity:2 (fun mode scale ->
          let custom = Option.get (Dom.query zoom_select "option[value=custom]") in
          let options = Jv.to_list El.of_jv (Jv.call (Jv.get Jv.global "Array") "from" [| Dom.get_prop zoom_select "options" |]) in
          let known = List.find_opt (fun o -> o != custom && Jv.strict_equal (Dom.get_prop o "value") (Jv.of_jstr (str mode))) options in
          Dom.set_prop custom "hidden" (Jv.of_bool (known <> None));
          Dom.set_text custom (Jstr.append (str (Jv.call (Jv.get Jv.global "Math") "round" [| Jv.of_float (Jv.to_float scale *. 100.) |])) (v "%"));
          Dom.set_prop zoom_select "value" (match known with Some o -> Dom.get_prop o "value" | None -> Jv.of_string "custom");
          if not !App_slides.slides && not (Jv.strict_equal (Jv.get (Jv.get (project ()) "meta") "zoom") mode) then
            ignore (Jv.call (project ()) "setMeta" [| Jv.obj [| "zoom", mode |] |]);
          Jv.undefined);
      "onLink", Jv.callback ~arity:1 (fun a -> Fut.to_promise ~ok:(fun () -> Jv.undefined) (Sync.guard (fun () -> follow_link a)));
    |] |] in
  preview_js := Some preview;
  page_colors ();
  let editor_state () = Jv.get (editor ()) "state" in
  let overlay = Jv.new' (cons Overlay.exports "Overlay") [| preview; viewer; Jv.obj [|
      "tags", Jv.callback ~arity:1 (fun _ -> if Js.truthy (call "showCursor" [||]) then tag_index () else Jv.null);
      "path", Jv.callback ~arity:1 (fun _ -> get "openPath");
      "doc", Jv.callback ~arity:1 (fun _ ->
          let p = get "openPath" in
          if not (Js.truthy p) then p
          else if Js.truthy (Dom.get_prop (el "source") "hidden") then Jv.null
          else Jv.get (editor_state ()) "doc");
      "head", Jv.callback ~arity:1 (fun _ -> Jv.get (Jv.get (Jv.get (editor_state ()) "selection") "main") "head");
      "versionOf", Jv.callback ~arity:1 (fun bytes -> Jv.call (get "textVersionOf") "get" [| bytes |]);
      "enabled", Jv.callback ~arity:1 (fun _ -> let p = Jv.get (settings ()) "predict" in if Jv.is_none p then Jv.true' else p);
    |] |] in
  Jv.set !js "overlay" overlay;
  let zoom = Jv.get (Jv.get (project ()) "meta") "zoom" in
  if Js.truthy zoom then Jv.set preview "mode" zoom;
  Jv.obj [| "viewer", viewer; "preview", preview; "slideWindow", Slide_window.to_js ();
            "bundleFiles", Lazy.force bundle_files; "downloads", Lazy.force downloads |]

let exports =
  Jv.obj [|
    "setup", Jv.callback ~arity:1 (fun _ -> setup ());
    "listOfBundle", Jv.callback ~arity:1 (fun _ -> list_of_bundle ());
    "showDownloads", Jv.callback ~arity:1 (fun _ -> show_downloads (); Jv.undefined);
  |]
