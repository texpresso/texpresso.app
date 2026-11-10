(* The panel in a corner (feedback.ml), its tabs: feedback, while in beta,
   in the sidebar and in the header where the sidebar is hidden; AI
   assistance once enabled in the settings (assist.ml), in the sidebar and
   the View menu: its tools (assist_tools.ml), the changes it makes, under
   review in the editor (review.ml), where the user is.

   (A port of a section of the script of index.html.) *)

open Brr
open App

let ( let* ) = Sync.( let* )
let ok = Sync.ok

let review = ref Jv.null
let panel = ref Jv.null
let assist = ref Jv.null
let open_path () = get "openPath"
let source_hidden () = Js.truthy (Dom.get_prop (el "source") "hidden")
let has_file p = Jv.to_bool (Jv.call (files ()) "has" [| p |])
let doc () = Jv.get (Jv.get (editor ()) "state") "doc"
let dispatch o = ignore (Jv.call (editor ()) "dispatch" [| Jv.obj o |])
let error text = Jv.Error.v text
let promise f = Fut.to_promise ~ok:Fun.id f
let new_promise f = Jv.new' (Jv.get Jv.global "Promise") [| Jv.callback ~arity:1 (fun resolve -> f resolve; Jv.undefined) |]
let scroll_into_view pos = Jv.call (Cm.get "EditorView") "scrollIntoView" [| pos; Jv.obj [| "y", Jv.of_string "center" |] |]
let panel_pane tab = Option.get (Dom.query (el "feedback-dialog") (Printf.sprintf ".pane[data-tab=%s]" tab))
(* The conversation of AI assistance about a project, kept in this
   browser *)
let ai_conversation_key id = Jstr.append (v "texpresso.ai.conversation.") (str id)

(* A file shown in the editor for AI assistance, the focus left where it
   was (the panel) *)
let show_file_keeping_focus path =
  if not (Jv.strict_equal (open_path ()) path && not (source_hidden ())) then begin
    let focused = Jv.get (Jv.get Jv.global "document") "activeElement" in
    ignore (call "openFile" [| path |]);
    if Js.truthy focused && Jv.to_bool (Jv.call (El.to_jv (el "feedback-dialog")) "contains" [| focused |]) then
      ignore (Jv.call focused "focus" [||])
  end

(* A change of AI assistance: made once the user does not type *)
let ai_edits = ref 0
let ai_edit_idle_ms = 1500.
let rec wait_typing () =
  let left = !App_compile.last_edit +. ai_edit_idle_ms -. performance_now () in
  if left > 0. then
    let* _ = Sync.await_js (new_promise (fun resolve -> ignore (Jv.call Jv.global "setTimeout" [| resolve; Jv.of_float left |]))) in
    wait_typing ()
  else ok ()
let wait_idle () =
  incr ai_edits;
  let fut, set = Fut.create () in
  App_outline.when_idle (Printf.sprintf "ai-edit %d" !ai_edits) (fun () -> set (Ok ()));
  fut

(* A file created by AI assistance: made empty (as New file), then its text
   typed in the editor, marked for review as a whole; → its path *)
let ai_create path text : Jv.t Fut.or_error =
  let made = Project.normalize_path (Jstr.trim (if Jv.is_none path then Jstr.empty else str path)) in
  match made with
  | None -> Fut.return (Error (error (Jstr.append (str path) (v ": not a path in the project (relative, without ..)."))))
  | Some made ->
    let exists () = Error (error (Jstr.append made (v " exists: change it with edit_file."))) in
    if has_file (Jv.of_jstr made) then Fut.return (exists ())
    else if not (Project.is_text made (Jv.of_string "")) then Fut.return (Error (error (Jstr.append made (v ": not the name of a text file."))))
    else
      let* () = wait_typing () in
      let* () = wait_idle () in
      if has_file (Jv.of_jstr made) then Fut.return (exists ())
      else begin
        ignore (Jv.call (project ()) "put" [| Jv.of_jstr made; Jv.of_string "" |]);
        App_files.open_dirs_of made;
        show_file_keeping_focus (Jv.of_jstr made);
        dispatch [| "changes", Jv.obj [| "from", Jv.of_int 0; "insert", text |]; "userEvent", Jv.of_string "ai.edit" |];
        ignore (Jv.call !review "add" [| Jv.of_jstr made; Jv.of_list Fun.id [ Jv.obj [|
            "from", Jv.of_int 0; "to", Jv.get (doc ()) "length"; "deleted", Jv.of_string ""; "created", Jv.true' |] ] |]);
        ok (Jv.of_jstr made)
      end

(* A change of AI assistance: made once the user does not type, in the
   editor, marked for review; → the lines changed *)
let ai_edit path changes_of : Jv.t Fut.or_error =
  let* () = wait_typing () in
  let* () = wait_idle () in
  if not (has_file path) then Fut.return (Error (error (Jstr.append (str path) (v " is no longer in the project."))))
  else begin
    show_file_keeping_focus path;
    let text = Jv.call (doc ()) "toString" [||] in
    let changes = Jv.apply changes_of [| text |] in
    if Jv.to_int (Jv.get changes "length") = 0 then ok (Jv.of_list Fun.id [])
    else begin
      let set = Jv.call (Jv.get (editor ()) "state") "changes" [| changes |] in
      let placed = Jv.of_list (fun c ->
          let from = Jv.to_int (Jv.call set "mapPos" [| Jv.get c "from"; Jv.of_int (-1) |]) in
          Jv.obj [| "from", Jv.of_int from; "to", Jv.of_int (from + Jv.to_int (Jv.get (Jv.get c "insert") "length"));
                    "deleted", Jv.call text "slice" [| Jv.get c "from"; Jv.get c "to" |] |])
          (Jv.to_list Fun.id changes) in
      dispatch [| "changes", set; "userEvent", Jv.of_string "ai.edit";
                  "effects", scroll_into_view (Jv.get (Jv.Jarray.get placed 0) "from") |];
      ignore (Jv.call !review "add" [| path; placed |]);
      let d = doc () in
      let line pos = Jv.get (Jv.call d "lineAt" [| pos |]) "number" in
      ok (Jv.of_list (fun h -> Jv.obj [| "from", line (Jv.get h "from"); "to", line (Jv.get h "to") |]) (Jv.to_list Fun.id placed))
    end
  end

(* The provider of AI assistance (Settings), or what it lacks *)
let ai_provider () =
  let ai = Jv.get (settings ()) "ai" in
  let config = Jv.call Ai.exports "providerConfig" [| ai |] in
  let provider = Jv.get ai "provider" in
  let key = Jv.call Ai.exports "loadKey" [| provider |] in
  let models = Jv.get ai "models" in
  let model = if Jv.is_none models then Jv.undefined else Jv.get' models (str provider) in
  let model = if Jv.is_none model then Jv.of_string "" else model in
  if not (Js.test (Js.re {|^https?:\/\/|}) (str (Jv.get config "url"))) then Jv.obj [| "missing", Jv.of_string "Enter the URL of the endpoint in" |]
  else if Js.truthy (Jv.get config "needsKey") && not (Js.truthy key) then
    Jv.obj [| "missing", Jv.of_string "Enter your API key (kept for this tab, unless remembered) in" |]
  else if not (Js.truthy model) then Jv.obj [| "missing", Jv.of_string "Choose a model in" |]
  else Jv.obj [| "config", config; "key", key; "model", model |]

(* Where the user is, for AI assistance (assist_tools.ml, whereText) *)
let where_now () =
  let preview = preview () and slide_window = get "slideWindow" in
  let count = Preview.count preview in
  let visible = List.sort Int.compare (List.filter (fun i -> i < count) preview.visible) in
  let w = Jv.obj [| "file", Jv.null;
                    "preview", Jv.obj [| "page", Jv.of_int (preview.current + 1); "count", Jv.of_int count;
                                         "onScreen", Jv.of_list (fun i -> Jv.of_int (i + 1)) visible |] |] in
  let index = Jv.to_int (Jv.get slide_window "index") in
  let window_shows = if Js.truthy (Jv.get slide_window "open") && index >= 0 then Jv.of_int (index + 1) else Jv.null in
  if !App_slides.slides then Jv.set w "slides" (Jv.obj [| "frame", Jv.null; "slide", Jv.null; "slideWindow", window_shows |]);
  let path = open_path () in
  if Js.truthy path && not (source_hidden ()) then begin
    let state = Jv.get (editor ()) "state" in
    let doc = Jv.get state "doc" and sel = Jv.get (Jv.get state "selection") "main" in
    let at pos = let line = Jv.call doc "lineAt" [| pos |] in
      Jv.obj [| "line", Jv.get line "number"; "column", Jv.of_int (Jv.to_int pos - Jv.to_int (Jv.get line "from") + 1) |] in
    Jv.set w "file" path;
    let cursor = at (Jv.get sel "head") in
    Jv.set w "cursor" cursor;
    if not (Js.truthy (Jv.get sel "empty")) then begin
      let text = Jv.to_jstr (Jv.call doc "sliceString" [| Jv.get sel "from"; Jv.get sel "to" |]) in
      let text = if Jstr.length text > 4000 then Jstr.append (Jstr.slice ~stop:4000 text) (v "\n[… cut: read the file for the rest]") else text in
      Jv.set w "selection" (Jv.obj [| "from", at (Jv.get sel "from"); "to", at (Jv.get sel "to"); "text", Jv.of_jstr text |])
    end;
    let line = Jv.to_int (Jv.get cursor "line") in
    Jv.set w "cursorPages" (if App_index.tag_index () = None then Jv.null
                            else Jv.of_list (fun p -> Jv.of_int (p + 1)) (App_index.pages_showing (Jv.to_jstr path) line line));
    if !App_slides.slides then begin
      let list = Jv.to_list Fun.id (Jv.call Beamer.exports "frames" [| Jv.call doc "toString" [||] |]) in
      let rec find i = function
        | [] -> None
        | f :: r -> if line >= Jv.to_int (Jv.get f "from") && line <= Jv.to_int (Jv.get f "to") then Some (i, f) else find (i + 1) r in
      let frame = match find 0 list with
        | None -> Jv.null
        | Some (i, f) -> Js.merge (Jv.obj [| "number", Jv.of_int (i + 1) |]) f in
      Jv.set w "slides" (Jv.obj [| "frame", frame;
                                   "slide", (match App_slides.slide_of_cursor () with Some s -> Jv.of_int (s + 1) | None -> Jv.null);
                                   "slideWindow", window_shows |])
    end
  end;
  w

let enable_ai () =
  let enabled = Js.truthy (Jv.get (Jv.get (settings ()) "ai") "enabled") in
  ignore (Jv.call !panel "enable" [| Jv.of_string "ai"; Jv.of_bool enabled |]);
  El.set_class (v "ai") enabled (Document.body G.document);
  Dom.set_prop (el "ai-sidebar") "hidden" (Jv.of_bool (not enabled));
  Dom.set_prop (el "feedback-box") "hidden" (Jv.of_bool (not (Js.truthy (Config.get "FEEDBACK_URL")) && not enabled));
  ignore (Jv.call !assist "configured" [||])

(* The quick actions: a question in the AI tab *)
let ask_ai text =
  ignore (Jv.call !panel "open" [| Jv.of_string "ai" |]);
  ignore (Jv.call !assist "ask" [| text |])

let bundle_binary = Js.re ~flags:"i" {|\.(pfb|pfm|afm|otf|ttf|tfm|vf|fmt|png|jpe?g|pdf|eps|gz|zip|enc\.gz)$|}
let decode data = Jv.of_jstr (Project.decode_text (Tarray.of_jv data))
let then_ p f = Jv.call p "then" [| Jv.callback ~arity:1 f |]

let rect_js (r : Tags.rect) = Jv.obj [| "x0", Jv.of_float r.x0; "x1", Jv.of_float r.x1; "y0", Jv.of_float r.y0; "y1", Jv.of_float r.y1 |]
let tools () =
  let layout index = Fut.map (function Ok r -> Ok r | Error e -> Error (Jv.Error.v (Jstr.v (Printexc.to_string e))))
      (Render.layout (viewer ()) (Jv.to_int index)) in
  let size index = Fut.to_promise ~ok:(fun (page : Xdv.result) ->
      Jv.obj [| "width", Jv.of_float page.pwidth; "height", Jv.of_float page.pheight |]) (layout index) in
  let n x = Jv.to_float x in
  (* (as printed: not in the colors of a dark theme) *)
  let image index width region =
    promise (
      let* size = Sync.await_js (size index) in
      let canvas_error = function Ok x -> Ok x | Error e -> Error (Jv.Error.v (Jstr.v (Printexc.to_string e))) in
      let dpr = let d = n (Jv.get Jv.global "devicePixelRatio") in if d = 0. || Float.is_nan d then 1. else d in
      let has_region = Js.truthy region in
      let r i = n (Jv.Jarray.get region i) in
      let page_width = if has_region then n width *. n (Jv.get size "width") /. (r 2 -. r 0) else n width in
      let canvas = Dom.el "canvas" in
      let* _ = Fut.map canvas_error
          (Render.render_page ~zoom:(Render.Fit (fun w -> page_width /. (w *. 96. /. 72. *. dpr)))
             (viewer ()) (Jv.to_int index) (El.to_jv canvas)) in
      let canvas =
        if not has_region then El.to_jv canvas
        else begin
          let c = El.to_jv canvas in
          let k = n (Jv.get c "width") /. n (Jv.get size "width") in
          let part = El.to_jv (Dom.el "canvas") in
          Jv.set part "width" (Jv.of_float (Float.round ((r 2 -. r 0) *. k)));
          Jv.set part "height" (Jv.of_float (Float.round ((r 3 -. r 1) *. k)));
          ignore (Jv.call (Jv.call part "getContext" [| Jv.of_string "2d" |]) "drawImage"
                    [| c; Jv.of_float (r 0 *. k); Jv.of_float (r 1 *. k); Jv.get part "width"; Jv.get part "height";
                       Jv.of_int 0; Jv.of_int 0; Jv.get part "width"; Jv.get part "height" |]);
          part
        end in
      let* blob = Sync.await_js (new_promise (fun resolve -> ignore (Jv.call canvas "toBlob" [| resolve; Jv.of_string "image/png" |]))) in
      let* url = Sync.await_js (new_promise (fun resolve ->
          let reader = Jv.new' (Jv.get Jv.global "FileReader") [||] in
          Jv.set reader "onload" (Jv.callback ~arity:1 (fun _ -> ignore (Jv.apply resolve [| Jv.get reader "result" |]); Jv.undefined));
          ignore (Jv.call reader "readAsDataURL" [| blob |]))) in
      let url = Jv.to_jstr url in
      ok (Jv.obj [| "width", Jv.get canvas "width"; "height", Jv.get canvas "height"; "media_type", Jv.of_string "image/png";
                    "data", Jv.of_jstr (Jstr.slice ~start:(Js.index_of url (v ",") + 1) url) |])) in
  Jv.apply (Jv.get Assist_tools.exports "assistTools") [| Jv.obj [|
      "files", Jv.callback ~arity:1 (fun _ ->
          Jv.of_list (fun path ->
              let data = Jv.call (files ()) "get" [| path |] in
              Jv.obj [| "path", path; "size", Jv.of_int (if Jv.is_none data then 0 else Jv.to_int (Jv.get data "length"));
                        "text", Jv.of_bool (Project.is_text (Jv.to_jstr path) data) |])
            (Jv.to_list Fun.id (Jv.call (project ()) "paths" [||])));
      "main", Jv.callback ~arity:1 (fun _ -> Jv.get (project ()) "main");
      "text", Jv.callback ~arity:1 (fun path ->
          let data = Jv.call (files ()) "get" [| path |] in
          if Jv.is_undefined data || not (Project.is_text (Jv.to_jstr path) data) then Jv.null
          else if Jv.strict_equal path (open_path ()) then Jv.call (doc ()) "toString" [||]
          else
            let st = Jv.call (get "states") "get" [| path |] in
            if not (Jv.is_none st) then Jv.call (Jv.get st "doc") "toString" [||] else decode data);
      "problems", Jv.callback ~arity:1 (fun _ -> Jv.call App_problems.exports "list" [||]);
      "log", Jv.callback ~arity:1 (fun _ -> Jv.call (get "decoder") "decode" [| Jv.call (get "log") "shown" [||] |]);
      "status", Jv.callback ~arity:1 (fun _ -> match Jv.to_string (get "markState") with
        | "busy" -> Jv.of_string "compiling" | "ok" -> Jv.of_string "compiled" | "error" -> Jv.of_string "failed" | _ -> Jv.undefined);
      "where", Jv.callback ~arity:1 (fun _ -> where_now ());
      "edit", Jv.callback ~arity:2 (fun path changes_of -> promise (ai_edit path changes_of));
      "create", Jv.callback ~arity:2 (fun path text -> promise (ai_create path text));
      "compiled", Jv.callback ~arity:1 (fun _ -> App_compile.idle ());
      "pages", Jv.obj [|
        "count", Jv.callback ~arity:1 (fun _ -> Jv.of_int (Array.length (viewer ()).doc.pages));
        "size", Jv.callback ~arity:1 size;
        "image", Jv.callback ~arity:3 image;
        "sourceAt", Jv.callback ~arity:3 (fun index x y ->
            match App_index.tag_index () with
            | None -> Jv.call (Jv.get Jv.global "Promise") "resolve" [| Jv.undefined |]
            | Some tags ->
              Fut.to_promise ~ok:Fun.id (Fut.map (fun glyphs ->
                  match Tags.source_at tags glyphs (n x) (n y) App_index.text_of with
                  | None -> Ok Jv.null
                  | Some found ->
                    Ok (Jv.obj [| "path", Jv.of_jstr (App_engine.project_file found.file);
                                  "line", Jv.of_int found.line; "column", Jv.of_int found.column |]))
                  (App_index.page_glyphs (Jv.to_int index))));
        "placesOf", Jv.callback ~arity:2 (fun path line ->
            match App_index.tag_index () with
            | None -> Jv.call (Jv.get Jv.global "Promise") "resolve" [| Jv.null |]
            | Some tags ->
              let line = Jv.to_int line and path = Jv.to_jstr path in
              let text = Project.decode_text (match App_index.text_of path with
                  | Some b -> b | None -> Tarray.create Tarray.Uint8 0) in
              let lines = Jstr.cuts ~sep:(v "\n") text in
              let text = match List.nth_opt lines (line - 1) with Some t -> t | None -> Jstr.empty in
              let length = Jv.to_int (Jv.get (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.of_jstr text |]) "length") in
              promise (
                let rec go acc = function
                  | [] -> ok (Jv.of_list Fun.id (List.rev acc))
                  | page :: rest ->
                    Fut.bind (App_index.page_glyphs page) (fun glyphs ->
                        let rects = Tags.range_rects tags glyphs path line 0 line length App_index.text_of in
                        go (Jv.obj [| "page", Jv.of_int page; "rects", Jv.of_list rect_js rects |] :: acc) rest) in
                go [] (App_index.pages_showing path line line)));
      |];
      "bundle", Jv.obj [|
        "text", Jv.callback ~arity:1 (fun name ->
            if Js.test bundle_binary (str name) then
              Jv.call (Jv.get Jv.global "Promise") "reject" [| Jv.new' (Jv.get Jv.global "Error") [| Jv.of_jstr (Jstr.append (str name) (v " is not a text file.")) |] |]
            else
              then_ (Jv.call (Jv.call (get "bundleFiles") "get" [| name |]) "catch" [| Jv.callback ~arity:1 (fun _ -> Jv.null) |])
                (fun data -> if Js.truthy data then decode data else Jv.null));
        "names", Jv.callback ~arity:1 (fun _ ->
            then_ (Jv.call App_preview.exports "listOfBundle" [||]) (fun list ->
                if Jv.is_none list then Jv.of_list Fun.id [] else Jv.call (Jv.get Jv.global "Array") "from" [| Jv.call list "keys" [||] |]));
      |];
    |] |]

let setup () =
  let ed () = editor () in
  review := Jv.new' (Jv.get Review.exports "Review") [| Jv.obj [|
      "Decoration", Cm.get "Decoration"; "ViewPlugin", Cm.get "ViewPlugin";
      "path", Jv.callback ~arity:1 (fun _ -> open_path ());
      "restore", Jv.callback ~arity:4 (fun path from to_ text ->
          show_file_keeping_focus path;
          let doc = doc () in
          let len = Jv.to_int (Jv.get doc "length") in
          let from = min (Jv.to_int from) len in
          let to_ = min (max (Jv.to_int to_) from) len in
          let inserted = Jv.call doc "sliceString" [| Jv.of_int from; Jv.of_int to_ |] in
          dispatch [| "changes", Jv.obj [| "from", Jv.of_int from; "to", Jv.of_int to_; "insert", text |]; "userEvent", Jv.of_string "ai.undo" |];
          Jv.obj [| "line", Jv.get (Jv.call (Jv.get (Jv.get (ed ()) "state") "doc") "lineAt" [| Jv.of_int from |]) "number"; "text", inserted |]);
      (* (its folder too, when left empty: the model made it) *)
      "remove", Jv.callback ~arity:1 (fun path -> if has_file path then ignore (Jv.call (project ()) "remove" [| path |]); Jv.undefined);
      "changed", Jv.callback ~arity:1 (fun _ ->
          if not (source_hidden ()) then ignore (Jv.call (ed ()) "dispatch" [| Jv.obj [||] |]);
          ignore (Jv.call !assist "reviewed" [||]);
          Jv.undefined) |] |];
  let blinking = List.map el [ "feedback-sidebar"; "feedback-open"; "ai-sidebar" ] in
  panel := Jv.apply (Jv.get Feedback.exports "setupPanel") [| El.to_jv (el "feedback-dialog"); Jv.obj [|
      (* Closed: the buttons that open it again blink *)
      "closed", Jv.callback ~arity:1 (fun _ ->
          List.iter (fun b ->
              if not (Js.truthy (Dom.get_prop b "hidden")) then begin
                El.set_class (v "blink") false b;
                ignore (Dom.get_prop b "offsetWidth"); (* restarts the animation *)
                El.set_class (v "blink") true b
              end) blinking;
          Jv.undefined) |] |];
  List.iter (fun b -> ignore (Jv.call (El.to_jv b) "addEventListener" [| Jv.of_string "animationend"; Jv.callback ~arity:1 (fun _ ->
      El.set_class (v "blink") false b; Jv.undefined) |])) blinking;
  let bundle = get "bundle" in
  if Js.truthy (Config.get "FEEDBACK_URL") then begin
    ignore (Jv.apply (Jv.get Feedback.exports "setupFeedback") [| El.to_jv (panel_pane "feedback"); Jv.obj [|
        "url", Config.get "FEEDBACK_URL"; "version", Config.get "VERSION"; "bundle", Jv.callback ~arity:1 (fun _ -> Jv.get bundle "name");
        "crashes", Jv.of_bool (Js.truthy (Config.get "CRASH_URL")); "settings", Jv.callback ~arity:1 (fun _ ->
            ignore (Jv.call (El.to_jv (el "settings")) "click" [||]); Jv.undefined) |] |]);
    ignore (Jv.call !panel "enable" [| Jv.of_string "feedback"; Jv.true' |]);
    List.iter (fun id -> Dom.on' (el id) Ev.click (fun _ -> ignore (Jv.call !panel "open" [| Jv.of_string "feedback" |])))
      [ "feedback-sidebar"; "feedback-open" ];
    Dom.set_prop (el "feedback-sidebar") "hidden" Jv.false';
    Dom.set_prop (el "feedback-open") "hidden" Jv.false'
  end;
  assist := Jv.apply (Jv.get Assist.exports "setupAssist") [| El.to_jv (panel_pane "ai"); Jv.obj [|
      "provider", Jv.callback ~arity:1 (fun _ -> ai_provider ());
      "tools", tools ();
      "where", Jv.callback ~arity:1 (fun _ -> Jv.apply (Jv.get Assist_tools.exports "whereText") [| where_now () |]);
      "about", Jv.callback ~arity:1 (fun _ ->
          Jv.of_jstr (Jstr.concat [ v "The project \""; str (Jv.get (project ()) "name"); v "\" is compiled with ";
                                    str (Jv.call (Config.get "ENGINES") "get" [| get "engine" |]); v " and "; str (Jv.get bundle "title"); v "." ]));
      "settings", Jv.callback ~arity:1 (fun _ -> App_settings.show_settings (Jv.of_string "ai"); Jv.undefined);
      "changed", Jv.callback ~arity:1 (fun _ -> Jv.call !panel "refresh" [||]);
      "review", !review;
      "store", Jv.obj [|
        "load", Jv.callback ~arity:1 (fun _ ->
            try Jv.call (Jv.get Jv.global "JSON") "parse" [| Jv.call (Jv.get Jv.global "localStorage") "getItem"
                                                                [| Jv.of_jstr (ai_conversation_key (Jv.get (project ()) "id")) |] |]
            with Jv.Error _ -> Jv.null);
        "save", Jv.callback ~arity:1 (fun data ->
            let key = Jv.of_jstr (ai_conversation_key (Jv.get (project ()) "id")) in
            let storage = Jv.get Jv.global "localStorage" in
            (try
               if Js.truthy data && Jv.to_int (Jv.get (Jv.get data "history") "length") > 0 then
                 ignore (Jv.call storage "setItem" [| key; Jv.call (Jv.get Jv.global "JSON") "stringify" [| data |] |])
               else ignore (Jv.call storage "removeItem" [| key |])
             with Jv.Error e ->
               Console.warn [ Jv.of_string "AI assistance: the conversation is not kept:"; Jv.of_jstr (Jv.Error.message e) ]);
            Jv.undefined) |];
      "show", Jv.callback ~arity:1 (fun o ->
          ignore (call "openFile" [| Jv.get o "path" |]);
          reveal "edit";
          let pos = min (Jv.to_int (Jv.get o "from")) (Jv.to_int (Jv.get (doc ()) "length")) in
          dispatch [| "selection", Jv.obj [| "anchor", Jv.of_int pos |]; "effects", scroll_into_view (Jv.of_int pos) |];
          Jv.undefined) |] |];
  enable_ai ();
  Dom.on' (el "ai-sidebar") Ev.click (fun _ -> ignore (Jv.call !panel "open" [| Jv.of_string "ai" |]));
  (* Open at first, as it was left since; not over the editor of a small
     screen (not on a first visit: the welcome, then the panel at the next
     one) *)
  ignore (Jv.call !panel "restore" [| Jv.obj [| "open", Jv.of_bool (
      Js.truthy (Config.get "FEEDBACK_URL")
      && Js.truthy (Jv.get (Jv.call Jv.global "matchMedia" [| Jv.of_string "(min-width: 600px)" |]) "matches")
      && not (Js.truthy (get "firstVisit"))) |] |])

let exports =
  Jv.obj [|
    "setup", Jv.callback ~arity:1 (fun _ -> setup (); Jv.undefined);
    "review", Jv.callback ~arity:1 (fun _ -> !review);
    "panel", Jv.callback ~arity:1 (fun _ -> !panel);
    "assist", Jv.callback ~arity:1 (fun _ -> !assist);
    "enableAi", Jv.callback ~arity:1 (fun _ -> enable_ai (); Jv.undefined);
    "askAi", Jv.callback ~arity:1 (fun text -> ask_ai text; Jv.undefined);
  |]
