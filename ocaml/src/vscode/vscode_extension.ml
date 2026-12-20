(* The VS Code extension of TeXpresso (an experiment, vscode/,
   media/extension.js): a web extension (no Node), whose webview runs the
   app's engine (JSPI) and shows the pages as the app does (vscode_view.ml,
   media/view.js). The extension sends it the files of the workspace
   folder, the texts as they are edited and the state of the editor; it
   does what the pages ask of the editor (the selection made from them,
   the source of a place, editing), shows the problems of a run and its
   outline. The messages: vscode_protocol.ml; the API of VS Code:
   vscode_api.ml.

   The engine is the extension's (media/app/, vscode/pack.sh), with its
   bundle of TeX Live files (media/app/bundle.json), whose files come from
   where it says (the app's bucket, any origin may read it), kept by the
   webview. *)

module A = Vscode_api
module P = Vscode_protocol
module E = Page_editor

(* What the view said and what was done for it, for the tests (a web
   extension writes in the workspace only) *)
let log = Buffer.create 256
let note folder text =
  Buffer.add_string log (text ^ "\n");
  if A.config_bool "openOnStart" then A.write_file (A.join (A.folder_uri folder) ".texpresso-status") (Buffer.contents log)

let diagnostics = lazy (A.diagnostics "texpresso")
(* What the engine says as it runs (its rollbacks, its runs), in View > Output *)
let output = lazy (A.output_channel "TeXpresso")
(* What the view says last (in the status bar) *)
let status = lazy (A.status_item ~command:"texpresso.preview")

(* Places: those of the tags (lines from 1, columns in code points) in
   VS Code's (lines from 0, UTF-16 units), in a document *)
let to_vscode doc (p : E.pos) =
  let line = Int.max 0 (Int.min (p.line - 1) (A.line_count doc - 1)) in
  { A.line; character = A.units (A.line_text doc line) p.column }
let of_vscode doc (p : A.position) =
  { E.line = p.line + 1; column = A.code_points (A.line_text doc p.line) p.character }
let before (a : A.position) (b : A.position) = a.line < b.line || (a.line = b.line && a.character < b.character)
let show_position (p : A.position) = Printf.sprintf "%d:%d" (p.line + 1) p.character

(* The outline of the last run (the sections as TeX ran them); while an
   edit is compiled, the symbols wait for the next one (3 s at most) *)
let outline : (A.folder option * P.section list) ref = ref (None, [])
let outline_next : (unit Fut.t * (unit -> unit)) option ref = ref None
let outline_sent () =
  if Option.is_none !outline_next then begin
    let f, set = Fut.create () in
    let set_once = let done_ = ref false in fun () -> if not !done_ then (done_ := true; set ()) in
    outline_next := Some (f, set_once)
  end
let outline_received folder sections =
  outline := (Some folder, sections);
  Option.iter (fun (_, set) -> set ()) !outline_next;
  outline_next := None
let outline_wait () = match !outline_next with
  | None -> Fut.return ()
  | Some (f, set) -> ignore (A.set_timeout 3000 set); f

let document_symbols doc =
  Fut.map (fun () ->
      let folder, sections = !outline in
      match folder, A.folder_of (A.uri doc) with
      | Some f, Some g when A.same_folder f g ->
        let path = A.relative (A.uri doc) and count = A.line_count doc in
        let sections = List.filter (fun (s : P.section) -> Jstr.equal s.file path && s.line <= count) sections in
        let start (s : P.section) = to_vscode doc { line = s.line; column = s.column } in
        let line_end line = { A.line; character = Jstr.length (A.line_text doc line) } in
        (* Each section up to the next one of its level or above, with
           those deeper before it nested *)
        let rec nest = function
          | [] -> []
          | (s : P.section) :: rest ->
            let rec split acc = function
              | (r : P.section) :: l when r.level > s.level -> split (r :: acc) l
              | l -> List.rev acc, l in
            let inside, after = split [] rest in
            let at = start s in
            let head_end = line_end at.line in
            let stop = match after with r :: _ -> start r | [] -> line_end (count - 1) in
            { A.name = (if Jstr.is_empty s.title then Jstr.v s.kind else s.title); detail = s.kind;
              kind = (if s.kind = "frame" then A.Object else A.Module);
              range = { start = at; stop = (if before stop head_end then head_end else stop) };
              head = { start = at; stop = head_end }; children = nest inside }
            :: nest after in
        nest sections
      | _ -> [])
    (outline_wait ())

(* The files of the folder, read as the engine looks them up (the folder
   is not listed): the text of a document open, else the file, if the
   listing of its directory has it; then those of the directories of
   TEXINPUTS (vscode_texinputs.ml), known to the engine by the path it
   asked for (located). The listings are kept until a file is created or
   deleted there; the paths asked for are watched (Files) *)
module T = Vscode_texinputs

let open_texts folder =
  List.filter_map (fun d -> match A.folder_of (A.uri d) with
      | Some f when A.same_folder f folder -> Some (A.relative (A.uri d), P.Text (A.text d))
      | _ -> None) (A.documents ())

(* The paths asked for (normal), and those found in a directory of
   TEXINPUTS: the file there *)
let asked : bool Js.Strings.t = Js.Strings.create 64 (* (whether the distribution has one of its names) *)
let located : A.uri Js.Strings.t = Js.Strings.create 16

(* The entries of TEXINPUTS of the pages shown *)
let texinputs : T.entry list ref = ref [ T.Default ]

(* A path of the folder (not above it), without ./ *)
let rec normal path =
  if String.starts_with ~prefix:"./" path then normal (String.sub path 2 (String.length path - 2))
  else if path = "" || path.[0] = '/' || List.exists (String.equal "..") (String.split_on_char '/' path) then None
  else Some path

(* An absolute path of the engine (/dir/file, or P:/dir/file on Windows):
   the path of its URI on the file system of the folder, . and .. resolved *)
let absolute path =
  let n = String.length path in
  if n > 0 && path.[0] = '/' then Some (T.normalize path)
  else if n >= 3 && path.[1] = ':' && path.[2] = '/'
          && (match path.[0] with 'A' .. 'Z' | 'a' .. 'z' -> true | _ -> false) then
    Some (T.normalize ("/" ^ path))
  else None

(* The absolute paths asked for, watched (show_pages: a file created or
   changed there sent) *)
let watch_absolute : (string -> A.uri -> unit) ref = ref (fun _ _ -> ())

(* The file of a path of the engine: in a directory of TEXINPUTS, else in
   the folder *)
let uri_of folder path =
  let s = Jstr.to_string path in
  match Js.Strings.find_opt located (Option.value (normal s) ~default:s) with
  | Some u -> u
  | None -> A.join (A.folder_uri folder) (Option.value (normal s) ~default:s)

(* The path of a document for the engine: of the folder, or a file found in
   a directory of TEXINPUTS *)
let path_of folder uri =
  match A.folder_of uri with
  | Some f when A.same_folder f folder -> Some (A.relative uri)
  | _ ->
    let key = A.uri_key uri in
    Js.Strings.fold (fun p u acc -> if Option.is_none acc && A.uri_key u = key then Some (Jstr.v p) else acc) located None

let read_uri uri =
  let key = A.uri_key uri in
  match List.find_opt (fun d -> A.uri_key (A.uri d) = key) (A.documents ()) with
  | Some d -> Fut.return (Some (P.Text (A.text d)))
  | None -> Fut.map (Option.map (fun b -> P.Bytes b)) (A.read_file uri)

(* The first of the paths the engine looks up: in the folder, then in the
   directories of TEXINPUTS before its default entry (the distribution);
   after it, if the distribution has none of them (in_bundle) *)
let provide folder ~in_bundle paths =
  let texts = open_texts folder in
  let normals = List.filter_map (fun p -> Option.map (fun s -> p, s) (normal (Jstr.to_string p))) paths in
  List.iter (fun (_, s) -> Js.Strings.replace asked s in_bundle) normals;
  let rec in_folder = function
    | [] -> Fut.return None
    | p :: rest ->
      let s = Jstr.to_string p in
      match absolute s with
      | Some a ->
        (* (outside the folder: read from the disk, as LaTeX does) *)
        let uri = A.with_path (A.folder_uri folder) a in
        Js.Strings.replace asked s in_bundle;
        !watch_absolute s uri;
        Fut.bind (read_uri uri) (function
            | Some f -> Js.Strings.replace located s uri; Fut.return (Some (p, f))
            | None -> in_folder rest)
      | None ->
      match List.find_opt (fun (q, _) -> Jstr.equal q p) texts with
      | Some (_, f) -> Fut.return (Some (p, f))
      | None ->
        match normal (Jstr.to_string p) with
        | None -> in_folder rest
        | Some s ->
          Fut.bind (T.in_dir (A.folder_uri folder) s) (function
              | None -> in_folder rest
              | Some uri -> Fut.bind (A.read_file uri) (function
                  | Some b -> Fut.return (Some (p, P.Bytes b))
                  | None -> in_folder rest)) in
  let rec in_entries = function
    | [] -> Fut.return None
    | T.Default :: rest -> if in_bundle then Fut.return None else in_entries rest
    | (T.Dir _ as e) :: rest ->
      let rec each = function
        | [] -> in_entries rest
        | (p, s) :: others ->
          Fut.bind (T.find e s) (function
              | None -> each others
              | Some uri ->
                Fut.bind (read_uri uri) (function
                    | None -> each others
                    | Some f -> Js.Strings.replace located s uri; Fut.return (Some (p, f)))) in
      each normals in
  Fut.bind (in_folder paths) (function
      | Some found -> Fut.return (Some found)
      | None -> in_entries !texinputs)

(* The problems of a run, VS Code's *)
let show_problems folder (problems : P.problem list) =
  let files = List.fold_left (fun acc (p : P.problem) ->
      match p.file, p.line with
      | Some file, Some line ->
        let uri = uri_of folder file in
        let key = A.uri_key uri in
        let doc = List.find_opt (fun d -> A.uri_key (A.uri d) = key) (A.documents ()) in
        let line = line - 1 in
        let text = match doc with Some d when line < A.line_count d -> A.line_text d line | _ -> Jstr.empty in
        let start, stop = match p.column with
          | Some c -> let s = A.units_of_bytes text (c - 1) in s, s + 1
          | None -> 0, Jstr.length text in
        let d = { A.start = { line; character = start }; stop = { line; character = stop } }, p.message,
                (match p.severity with "error" -> A.Error | "warning" -> A.Warning | _ -> A.Information) in
        let others = List.filter (fun (k, _, _) -> k <> key) acc in
        let mine = match List.find_opt (fun (k, _, _) -> k = key) acc with Some (_, _, l) -> l | None -> [] in
        (key, uri, mine @ [ d ]) :: others
      | _ -> acc) [] problems in
  A.set_diagnostics (Lazy.force diagnostics) (List.rev_map (fun (_, uri, l) -> uri, l) files)

(* The page of the webview: its scripts and styles are the extension's;
   the bundle's hosts, read only. The styles of the app's pages, in VS
   Code's colors. *)
let page_html ~view ~src ~data =
  Printf.sprintf {|<!doctype html><html><head><meta charset="utf-8">
<meta http-equiv="Content-Security-Policy" content="default-src 'none'; img-src %s blob: data:; style-src %s 'unsafe-inline'; font-src %s blob: data:; script-src %s 'wasm-unsafe-eval' blob:; worker-src blob: %s; connect-src %s %s blob: data:;">
<style>
  html, body { height: 100%%; margin: 0; }
  body { display: flex; flex-direction: column; background: var(--vscode-editor-background); color: var(--vscode-foreground);
    font-family: var(--vscode-font-family, sans-serif); font-size: var(--vscode-font-size, 13px); }
  .bar { display: flex; align-items: center; gap: 4px; padding: 3px 8px; border-bottom: 1px solid var(--vscode-panel-border, transparent); }
  .bar button, .bar select, .bar input { font: inherit; color: var(--vscode-input-foreground); background: var(--vscode-input-background);
    border: 1px solid var(--vscode-input-border, transparent); border-radius: 2px; }
  .bar button.icon { background: none; border: none; color: inherit; cursor: pointer; padding: 2px 6px; }
  .bar button.icon:hover { background: var(--vscode-toolbar-hoverBackground); }
  .bar input { width: 2.5rem; text-align: right; }
  .bar #zoom-out { margin-left: auto; }
  #pages { position: relative; flex: 1; overflow: auto; padding: 16px; display: flex; flex-direction: column; align-items: safe center; gap: 16px;
    background: #8a8a8a; touch-action: pan-x pan-y; }
  #pages:focus { outline: none; }
  #pages .page { flex: none; position: relative; background: white; box-shadow: 0 1px 4px rgba(0,0,0,.3); user-select: none; }
  #pages:not(.single) > .page { position: absolute; }
  #pages .pages-extent { flex: none; visibility: hidden; pointer-events: none; }
  #pages .page canvas { display: block; width: 100%% !important; height: 100%% !important; }
  #pages.over-text { cursor: text; }
  #pages .highlight { position: absolute; pointer-events: none; border-radius: 2px;
    background: rgba(255, 200, 0, .35); outline: 1px solid rgba(230, 160, 0, .8); animation: highlight-fade 1.6s ease-in 1 forwards; }
  @keyframes highlight-fade { 0%%, 60%% { opacity: 1; } 100%% { opacity: 0; } }
  #pages .cursor-mark { position: absolute; pointer-events: none; border-radius: 2px;
    background: rgba(74, 111, 165, .16); box-shadow: -3px 0 0 var(--vscode-focusBorder); }
  #pages .cursor-mark.caret { background: none; box-shadow: none; border-radius: 0; border-left: 2px solid var(--vscode-focusBorder); margin-left: -1px; }
  #pages .cursor-mark.selection { box-shadow: none; background: rgba(74, 111, 165, .28); }
  #preview-menu { position: fixed; z-index: 1000; min-width: 12rem; padding: 4px 0; background: var(--vscode-menu-background); color: var(--vscode-menu-foreground);
    border: 1px solid var(--vscode-menu-border, var(--vscode-widget-border, transparent)); border-radius: 6px; box-shadow: 0 4px 16px rgba(0,0,0,.25); }
  #preview-menu[hidden], #preview-menu [hidden] { display: none; }
  #preview-menu button { display: flex; justify-content: space-between; gap: 2rem; width: 100%%; padding: .3rem .8rem;
    border: 0; border-radius: 0; background: none; color: inherit; font: inherit; text-align: left; }
  #preview-menu button:hover:not(:disabled), #preview-menu button:focus-visible { background: var(--vscode-menu-selectionBackground); color: var(--vscode-menu-selectionForeground); outline: none; }
  #preview-menu button:disabled { color: var(--vscode-disabledForeground); cursor: default; }
  #preview-menu kbd { opacity: .7; font: inherit; font-size: .85em; }
  #preview-menu hr { margin: 4px 0; border: 0; border-top: 1px solid var(--vscode-menu-separatorBackground, var(--vscode-widget-border)); }
</style></head><body><div id="pages" tabindex="-1"></div>
<script type="module" src="%s"></script></body></html>|} src src src src src src data view

(* The engine a document asks for: "% !TEX program = lualatex" (or
   TS-program) in its first 20 lines, as in the app (app_engine.ml) *)
let magic_lines = 20
let magic_engine text =
  let lower = String.lowercase_ascii in
  let space c = c = ' ' || c = '\t' in
  let program line =
    (* %, spaces, !TEX, spaces, TS-, program, spaces, =, spaces, a word *)
    let n = String.length line in
    let rec skip i = if i < n && space line.[i] then skip (i + 1) else i in
    let word i = let j = ref i in
      while !j < n && (match line.[!j] with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false) do incr j done;
      String.sub line i (!j - i) in
    let starts i s = i + String.length s <= n && lower (String.sub line i (String.length s)) = s in
    if n = 0 || line.[0] <> '%' then None
    else
      let i = skip 1 in
      if not (starts i "!tex") then None
      else
        let j = skip (i + 4) in
        if j = i + 4 then None
        else
          let j = if starts j "ts-" then j + 3 else j in
          if not (starts j "program") then None
          else
            let k = skip (j + 7) in
            if k < n && line.[k] = '=' then Some (lower (word (skip (k + 1)))) else None in
  let lines = String.split_on_char '\n' (Jstr.to_string text) in
  List.find_map program (List.filteri (fun i _ -> i < magic_lines) lines)

(* The engine of a Start command ("lualatex", "xelatex"), for the pages
   shown, over the one the document asks for; None: the document's *)
let forced : string option ref = ref None

(* XeLaTeX unless asked for LuaLaTeX, with a bundle that has it *)
let engine_of (bundle : A.bundle) doc =
  (* (its first lines only: the magic comments are there) *)
  match (match !forced with Some e -> Some e | None -> magic_engine (A.text_to doc { line = magic_lines; character = 0 })) with
  | Some ("lualatex" | "luatex") when bundle.luatex -> "luatex", None
  | Some ("lualatex" | "luatex") -> "xetex", Some (Printf.sprintf "LuaLaTeX is not available with %s (texpresso.bundle): XeLaTeX" bundle.title)
  | _ -> "xetex", None

let panel : A.panel option ref = ref None
(* The paths of the files the view has as the texts of VS Code (the edits
   of these are sent as patches, the others in full) *)
let as_text : (string, unit) Hashtbl.t = Hashtbl.create 16
let post m =
  let mark = List.iter (fun (path, f) ->
      match f with
      | P.Text _ -> Hashtbl.replace as_text (Jstr.to_string path) ()
      | P.Bytes _ -> Hashtbl.remove as_text (Jstr.to_string path)) in
  (match m with
   | P.Init { files; _ } -> Hashtbl.reset as_text; mark files
   | P.Files put -> mark put
   | P.Provided { file = Some f; _ } -> mark [ f ]
   | _ -> ());
  Option.iter (fun p -> A.post p (P.encode_to_view m)) !panel

(* The editor of a file of the folder last used: the active one (none
   while the pages have the focus), else the last one seen, if still
   visible *)
let last_editor : A.editor option ref = ref None
let in_folder folder ed = Option.is_some (path_of folder (A.uri (A.document ed)))
let current_editor folder =
  (match A.active_editor () with Some ed when in_folder folder ed -> last_editor := Some ed | _ -> ());
  match !last_editor with
  | Some ed when List.exists (fun e -> e == ed) (A.visible_editors ()) -> Some ed
  | _ -> None

(* The editor, as the pages see it (page_editor.ml): the file shown, of
   the folder *)
let editor_state folder =
  match current_editor folder with
  | Some ed ->
    let doc = A.document ed in
    (match path_of folder (A.uri doc) with
     | Some path ->
       let anchor, head = A.selection ed in
       let a, b = if before head anchor then head, anchor else anchor, head in
       Some { P.selection = { path; anchor = of_vscode doc anchor; head = of_vscode doc head };
              offset = -1 (* (the view has the bytes: vscode_view.ml) *);
              selected = A.text_in doc { start = a; stop = b }; read_only = false }
     | None -> None)
  | None -> None

(* The editor of the main file: the active one; while another panel has
   the focus, the last one seen or a .tex file shown *)
let main_editor () =
  match A.active_editor () with
  | Some ed -> Some ed
  | None ->
    let visible = A.visible_editors () in
    match !last_editor with
    | Some ed when List.memq ed visible -> Some ed
    | _ -> List.find_opt (fun ed -> Filename.check_suffix (A.uri_key (A.uri (A.document ed))) ".tex") visible

(* ----------------------------------------------------------------
   Questions to the view: to the engine (completion, definitions), the
   stack of the caret, the files of the distribution *)

let asks : (P.answer option -> unit) Js.Ints.t = Js.Ints.create 8
let next_ask = ref 0
let ask question : P.answer option Fut.t =
  match !panel with
  | None -> Fut.return None
  | Some _ ->
    incr next_ask;
    let f, set = Fut.create () in
    Js.Ints.replace asks !next_ask set;
    post (P.Ask { id = !next_ask; question });
    f
let answered id answer = Option.iter (fun set -> Js.Ints.remove asks id; set (Some answer)) (Js.Ints.find_opt asks id)
let drop_asks () =
  let waiting = Js.Ints.fold (fun _ set acc -> set :: acc) asks [] in
  Js.Ints.reset asks;
  List.iter (fun set -> set None) waiting

(* The folder of the pages shown, the editor of the main file *)
let shown : A.folder option ref = ref None
let main_column : A.column option ref = ref None
let send_editor_now = ref (fun () -> ())
let note_shown text = Option.iter (fun f -> note f text) !shown

(* The files of the distribution, shown read only: texpresso-dist:/NAME *)
let dist_scheme = "texpresso-dist"
let dist_uri name = A.parse_uri (dist_scheme ^ ":/" ^ Jstr.to_string name)
let dist_text uri =
  let path = A.uri_path uri in
  let name = if String.length path > 0 && path.[0] = '/' then String.sub path 1 (String.length path - 1) else path in
  Fut.map (function Some (P.Data (Some b)) -> Some (Js.decode b) | _ -> None) (ask (P.Bundle_file (Jstr.v name)))

(* A file of the engine, of the folder (or of TEXINPUTS) or of the
   distribution (bundle://NAME) *)
let bundle_prefix = "bundle://"
let engine_uri folder path =
  let s = Jstr.to_string path in
  if String.starts_with ~prefix:bundle_prefix s then
    dist_uri (Jstr.v (String.sub s (String.length bundle_prefix) (String.length s - String.length bundle_prefix)))
  else uri_of folder path

(* A place of a file shown: line from 1, column in code points (or in
   bytes) *)
let show_place ?(bytes = false) uri line column =
  Fut.await (A.open_document uri) (function
      | Error _ -> A.error_message ("TeXpresso: cannot open " ^ A.uri_key uri)
      | Ok d ->
        Fut.await (A.show ?column:!main_column d) (function
            | Error _ -> ()
            | Ok ed ->
              let l = Int.max 0 (Int.min (line - 1) (A.line_count d - 1)) in
              let text = A.line_text d l in
              let p = { A.line = l; character = if bytes then A.units_of_bytes text column else A.units text column } in
              A.set_selection ed p p;
              A.reveal ed { start = p; stop = p };
              note_shown (Printf.sprintf "opened %s:%s" (A.uri_key uri) (show_position p))))

(* The stack of a glyph (Ctrl-click on the pages, texpresso.showStack in
   the editor): a list of its frames to go to, the one a click goes to
   marked → *)
let show_stack ~from folder (r : (P.stack, string) result) =
  let note folder text = note folder (Printf.sprintf "stack (%s)%s" from text) in
  match r with
  | Error reason ->
    note folder (": " ^ reason);
    A.info_message ("TeXpresso: no stack here (" ^ reason ^ ")")
  | Ok { frames = []; _ } -> note folder ": none"; A.info_message "TeXpresso: no stack here"
  | Ok { frames; target } ->
    let items = List.mapi (fun i (f : P.frame) ->
        let arrow = if (match target with Some t -> t = i | None -> false) then "→ " else "" in
        let where = match f.file with
          | Some file -> Printf.sprintf "%s:%d:%d" (Jstr.to_string file) f.line (f.column + 1)
          | None -> "?" in
        arrow ^ f.kind, where, if f.dist then "the distribution (read only)" else "") frames in
    note folder (": " ^ String.concat " | " (List.map (fun (k, w, _) -> k ^ " " ^ w) items));
    let go (f : P.frame) = match f.file with
      | None -> ()
      | Some file -> show_place (if f.dist then dist_uri file else uri_of folder file) f.line f.column in
    if A.config_string "testEdit" <> "" then
      (* (tests: no list, the innermost frame of the distribution shown) *)
      Option.iter go (List.find_opt (fun (f : P.frame) -> f.dist && Option.is_some f.file) frames)
    else
      Fut.await (A.quick_pick ~placeholder:"The stack of this place: the frame to go to" items)
        (Option.iter (fun i -> go (List.nth frames i)))

let show_caret_stack () =
  match !shown with
  | None -> A.error_message "TeXpresso: show the pages first"
  | Some folder ->
    !send_editor_now ();
    Fut.await (ask P.Caret_stack) (function
        | Some (P.Stack r) -> show_stack ~from:"caret" folder r
        | _ -> ())

(* ----------------------------------------------------------------
   Completion, definitions, hover *)

(* The path of a document for the engine, of the pages shown *)
let engine_path doc = Option.bind !shown (fun folder -> path_of folder (A.uri doc))

(* The texts of the TeX files read (for the labels), by path *)
let sources : Jstr.t Js.Strings.t = Js.Strings.create 16
let labels () =
  match !shown with
  | None -> []
  | Some folder ->
    let open_ = List.filter_map (fun d ->
        match path_of folder (A.uri d) with
        | Some p when Filename.check_suffix (Jstr.to_string p) ".tex" -> Some (Jstr.to_string p, A.text d)
        | _ -> None) (A.documents ()) in
    let others = Js.Strings.fold (fun p t acc -> if List.exists (fun (q, _) -> String.equal q p) open_ then acc else (p, t) :: acc) sources [] in
    List.concat_map (fun (p, t) -> Vscode_complete.labels_of (Jstr.v p) t) (open_ @ others)

(* The packages and classes: of the folder (its top), of the directories
   of TEXINPUTS (listed again as files come and go), of the distribution *)
let packages = ref None
let package_names () =
  let dist = match !packages with
    | Some f -> f
    | None ->
      let f = Fut.map (function Some (P.Names l) -> l | _ -> []) (ask P.Packages) in
      if Option.is_some !panel then packages := Some f;
      f in
  let dirs = match !shown with
    | None -> Fut.return []
    | Some folder ->
      Fut.map List.concat (Fut.of_list (Fut.return [ A.folder_uri folder ] :: List.map (function
          | T.Default -> Fut.return []
          | T.Dir { uri; recursive = false; _ } -> Fut.return [ uri ]
          | T.Dir { uri; recursive = true; _ } -> T.tree uri) !texinputs)) in
  Fut.bind dirs (fun dirs ->
      Fut.bind (Fut.of_list (List.map (fun d -> Fut.map fst (T.listing d)) dirs)) (fun local ->
          let local = List.concat_map (List.filter (fun n -> Filename.check_suffix n ".sty" || Filename.check_suffix n ".cls")) local in
          Fut.map (fun dist -> List.map Jstr.v local @ dist) dist))

let usage_table = ref (fun () -> Fut.return Json_value.null)

let now = A.now

(* The control sequence at a character of a line: its start and end *)
let cs_re = Js.re ~flags:"gu" {|\\(?:[\p{L}@]+|[^\p{L}\s])|}
let cs_at text character =
  Array.find_map (fun m ->
      let start = Brr.Regexp.Result.start_index m in
      let whole = Option.value (Js.group m 0) ~default:Jstr.empty in
      if start <= character && character < start + Jstr.length whole then Some (start, start + Jstr.length whole) else None)
    (Js.match_all cs_re text)

(* The definition of the control sequence at a place, as the engine has it
   now: its name, and where (bundle://NAME for a file of the distribution;
   line from 1, column in bytes) or why not *)
type definition = { name : Jstr.t; defined : (Jstr.t * int * int, Jstr.t) result }
let definition_at doc (pos : A.position) : definition option Fut.t =
  match engine_path doc with
  | None -> Fut.return None
  | Some path ->
    let text = A.line_text doc pos.line in
    let column = A.code_points text pos.character in
    Fut.map (function
        | Some (P.Fields (Some fields)) ->
          let fields = Array.of_list fields in
          let str i = if i < Array.length fields then fields.(i) else Jstr.empty in
          let num i = match int_of_string_opt (Jstr.to_string (str i)) with Some n -> n | None -> 0 in
          if Jstr.is_empty (str 0) then None
          else Some { name = str 0; defined = (if Jstr.is_empty (str 1) then Error (str 2) else Ok (str 1, num 2, num 3)) }
        | _ -> None)
      (ask (P.Query { kind = 3; path; line = pos.line + 1; column; arg = text; flag = 0 }))

let definitions doc pos token =
  match !shown with
  | None -> Fut.return []
  | Some folder ->
    Fut.bind (definition_at doc pos) (function
        | Some { name; defined = Ok (path, line, column) } when not (A.cancelled token) ->
          let uri = engine_uri folder path in
          Fut.map (function
              | Error _ -> []
              | Ok d ->
                let l = Int.max 0 (Int.min (line - 1) (A.line_count d - 1)) in
                let text = A.line_text d l in
                let c = A.units_of_bytes text column in
                let stop = Int.min (Jstr.length text) (c + Jstr.length name) in
                [ { A.target = uri; at = { start = { line = l; character = c }; stop = { line = l; character = stop } } } ])
            (A.open_document uri)
        | _ -> Fut.return [])

(* Whether the document loads a package at a line of a file, as the engine
   has it now (LaTeX defines \ver@NAME.sty; flag 2, QUERY_NOW in rmain.c:
   the run does not go back there) *)
let package_loaded path line name =
  let arg = Jstr.concat [ Jstr.v "ver@"; name; Jstr.v ".sty" ] in
  Fut.map (function Some (P.Fields (Some (first :: _))) -> Ok (Jstr.equal first arg) | _ -> Ok false)
    (ask (P.Query { kind = 1; path; line; column = 0; arg; flag = 2 }))

(* The environment whose name is at a character of a line: its name, start
   and end *)
let environment_re = Js.re ~flags:"g" {|\\(?:begin|end)\{([^{}\s]+)\}|}
let environment_at text character =
  Array.find_map (fun m ->
      let start = Brr.Regexp.Result.start_index m in
      let whole = Jstr.length (Option.value (Js.group m 0) ~default:Jstr.empty) in
      let name = Option.value (Js.group m 1) ~default:Jstr.empty in
      let from = start + whole - Jstr.length name - 1 in
      if from <= character && character < start + whole - 1 then Some (name, from, start + whole - 1) else None)
    (Js.match_all environment_re text)

(* The hover of a control sequence or environment: its hint (hint_tables.ml:
   what it does, its package and documentation), as the app's, where the
   engine has it defined (a link there) or why not *)
let hover doc (pos : A.position) token =
  let text = A.line_text doc pos.line in
  let range start stop = { A.start = { line = pos.line; character = start }; stop = { line = pos.line; character = stop } } in
  match !shown, engine_path doc with
  | Some folder, Some path ->
    (match environment_at text pos.character, cs_at text pos.character with
     | Some (env, start, stop), _ ->
       Fut.bind (ask (P.Query { kind = 2; path; line = pos.line + 1; column = start; arg = env; flag = 2 })) (fun answer ->
           let where = match answer with
             | Some (P.Fields (Some fields)) ->
               let rec find found = function
                 | name :: _ :: p :: _ :: _ :: rest -> find (if Jstr.equal name env then Some (Hint_tables.defined_in p) else found) rest
                 | _ -> found in
               find (Some (Hint_tables.defined_in (Jstr.v "?"))) fields
             | _ -> None in
           Fut.map (function
               | Ok (Some h) when not (A.cancelled token) ->
                 Option.map (fun md -> md, range start stop) (Vscode_complete.hint_markdown h)
               | _ -> None)
             (Hint_tables.hint_for ~kind:"environments" env where))
     | None, Some (start, stop) ->
       (* (on the backslash) *)
       Fut.bind (definition_at doc { pos with character = start + 1 }) (fun def ->
           let where = match def with
             | None -> None
             | Some { defined = Ok (p, _, _); _ } -> Some (Hint_tables.defined_in p)
             | Some { defined = Error reason; _ } ->
               let r = Jstr.to_string reason in
               let has sub = let n = String.length sub in
                 let rec go i = i + n <= String.length r && (String.sub r i n = sub || go (i + 1)) in go 0 in
               if has "primitive" then Some { (Hint_tables.defined_in Jstr.empty) with primitive = true }
               else if has "format" then Some (Hint_tables.defined_in Jstr.empty)
               else Some { (Hint_tables.defined_in (Jstr.v "?")) with undefined = String.equal r "undefined";
                                                                     loaded = package_loaded path (pos.line + 1) } in
           let name = match def with Some d -> d.name | None -> Js.Str.slice text start stop in
           Fut.map (fun hint ->
               if A.cancelled token then None
               else
                 let hint = match hint with Ok (Some h) -> Vscode_complete.hint_markdown h | _ -> None in
                 let code = "`" ^ Jstr.to_string name ^ "`" in
                 let place = match def with
                   | Some { defined = Ok (p, line, column); _ } ->
                     let ps = Jstr.to_string p in
                     let dist = String.starts_with ~prefix:bundle_prefix ps in
                     let file = if dist then String.sub ps (String.length bundle_prefix) (String.length ps - String.length bundle_prefix) else ps in
                     let link = A.command_uri "texpresso.openPlace"
                         (Json_value.obj [ "uri", Json_value.of_string (A.uri_key (engine_uri folder p));
                                           "line", Json_value.of_int line; "column", Json_value.of_int column ]) in
                     Some (Printf.sprintf "%s — defined in [%s:%d](%s)" code file line link)
                   | Some { defined = Error reason; _ } -> Some (Printf.sprintf "%s: %s" code (Jstr.to_string reason))
                   | None -> None in
                 match hint, place with
                 | None, None -> None
                 | Some h, None -> Some (h, range start stop)
                 | None, Some p -> Some (p, range start stop)
                 | Some h, Some p -> Some (h ^ "\n\n---\n\n" ^ p, range start stop))
             (Hint_tables.hint_for name where))
     | None, None -> Fut.return None)
  | _ -> Fut.return None

let complete_env = {
  Vscode_complete.ask;
  path = engine_path;
  labels;
  packages = package_names;
  usage = (fun () -> !usage_table ());
  now = (fun () -> now ());
}

(* ----------------------------------------------------------------
   The passes at the end of the document *)

let passes_status = lazy (A.status_item ~command:"texpresso.runPasses")
let passes_mode () = P.passes_of (A.config_string "passes")

(* ----------------------------------------------------------------
   The directories of TEXINPUTS of the pages shown, watched *)

let texinputs_watchers = ref []
let texinputs_source = ref ""

(* The engine of the pages shown chosen again (a Start command) *)
let rechoose = ref ignore

(* engine: of a Start command; the pages shown restarted with it *)
let show_pages ?engine context (bundle : A.bundle) =
  match !panel with
  | Some p ->
    (* (whatever the editor: one of the distribution, opened from the pages) *)
    A.reveal_panel p;
    if Option.is_some engine then (forced := engine; !rechoose ())
  | None ->
  match main_editor () with
  | None -> A.error_message "TeXpresso: open a .tex file first"
  | Some editor ->
    let doc = A.document editor in
    match A.folder_of (A.uri doc) with
    | None -> A.error_message "TeXpresso: save the file first"
    | Some folder ->
        forced := engine;
        let main = A.relative (A.uri doc) in
        let note = note folder in
        let media = A.join (A.extension_uri context) "media" in
        let p = A.panel "texpresso.pages" ~title:("TeXpresso: " ^ Jstr.to_string main) ~resources:[ media ] in
        panel := Some p;
        shown := Some folder;
        let html = page_html ~view:(A.webview_uri p (A.join media "view.js")) ~src:(A.csp_source p)
            ~data:(String.concat " " bundle.origins) in
        A.set_html p html;
        (* The engine of the main file; another one asked: the page again,
           with it *)
        let engine = ref "" in
        let choose () =
          let e, warning = engine_of bundle doc in
          Option.iter note warning;
          let changed = !engine <> "" && e <> !engine in
          engine := e;
          if changed && Option.is_some !panel then begin
            outline_sent ();
            drop_asks ();
            A.set_html p "";
            A.set_html p html
          end in
        choose ();
        rechoose := choose;
        (* A file read (asked for) sent again when it changes outside the
           editors *)
        let send_file path uri =
          if not (List.exists (fun d -> A.uri_key (A.uri d) = A.uri_key uri) (A.documents ())) then
            Fut.await (A.read_file uri) (Option.iter (fun b ->
                if Filename.check_suffix (Jstr.to_string path) ".tex" then Js.Strings.replace sources (Jstr.to_string path) (Js.decode b);
                outline_sent ();
                post (P.Files [ path, P.Bytes b ]))) in
        let watcher = A.watch folder (fun kind uri ->
            if kind <> A.Changed then T.forget uri;
            let path = A.relative uri in
            if kind <> A.Deleted && Js.Strings.mem asked (Jstr.to_string path) then send_file path uri) in
        (* The directories of TEXINPUTS: a file found there changed, sent;
           a file created there that was missing, sent *)
        let main_dir = A.join (A.uri doc) ".." in
        let watch_texinputs () =
          List.iter A.dispose !texinputs_watchers;
          T.reset ();
          let entries, source, ignored = T.entries ~folder:(A.folder_uri folder) ~main_dir in
          texinputs := entries;
          if source <> !texinputs_source || not (List.is_empty ignored) then begin
            texinputs_source := source;
            if source <> "" then note ("texinputs (" ^ source ^ "): " ^ T.describe entries);
            if not (List.is_empty ignored) then note ("texinputs: not understood: " ^ String.concat ", " ignored)
          end;
          texinputs_watchers := List.filter_map (function
              | T.Default -> None
              | T.Dir { uri = dir; recursive; _ } ->
                Some (A.watch_uri dir ~recursive (fun kind uri ->
                    if kind <> A.Changed then T.forget uri;
                    let key = A.uri_key uri in
                    let located_as = Js.Strings.fold (fun p u acc -> if A.uri_key u = key then Some p :: acc else acc) located [] in
                    match kind, located_as with
                    | A.Changed, _ :: _ -> List.iter (Option.iter (fun p -> send_file (Jstr.v p) uri)) located_as
                    | A.Created, _ ->
                      let name = Filename.basename (A.uri_path uri) in
                      Js.Strings.iter (fun s in_bundle ->
                          if Filename.basename s = name && not (Js.Strings.mem located s) then
                            Fut.await (provide folder ~in_bundle [ Jstr.v s ]) (Option.iter (fun (path, f) ->
                                outline_sent ();
                                note ("texinputs: " ^ s ^ " found");
                                post (P.Files [ path, f ]))))
                        (Js.Strings.copy asked)
                    | _ -> ()))) entries in
        watch_texinputs ();
        (* The files of absolute paths: their directories, a watcher per
           file *)
        let absolute_watchers = Js.Strings.create 8 in
        watch_absolute := (fun s uri ->
            if not (Js.Strings.mem absolute_watchers s) then
              Js.Strings.replace absolute_watchers s
                (A.watch_file uri (fun kind uri ->
                     if kind <> A.Deleted then begin
                       Js.Strings.replace located s uri;
                       send_file (Jstr.v s) uri
                     end)));
        let config = A.on_config (fun () ->
            watch_texinputs ();
            post (P.Passes (passes_mode ()))) in
        A.on_dispose p (fun () ->
            A.dispose watcher;
            A.dispose config;
            List.iter A.dispose !texinputs_watchers;
            texinputs_watchers := [];
            Js.Strings.iter (fun _ w -> A.dispose w) absolute_watchers;
            watch_absolute := (fun _ _ -> ());
            texinputs_source := "";
            T.reset ();
            Js.Strings.reset asked;
            Js.Strings.reset located;
            Js.Strings.reset sources;
            packages := None;
            drop_asks ();
            panel := None;
            shown := None;
            forced := None;
            rechoose := ignore;
            A.set_status (Lazy.force status) None;
            A.set_status (Lazy.force passes_status) None;
            A.set_diagnostics (Lazy.force diagnostics) []);
        let column = A.column editor in
        main_column := Some column;
        let send_editor () = post (P.Editor (editor_state folder)) in
        send_editor_now := send_editor;
        (* A file of the folder (or of TEXINPUTS) shown, then this *)
        let with_editor file f =
          Fut.await (A.open_document (uri_of folder file)) (function
              | Error _ -> ()
              | Ok d ->
                match List.find_opt (fun ed -> A.same_document (A.document ed) d) (A.visible_editors ()) with
                | Some ed -> last_editor := Some ed; f ed d
                | _ -> Fut.await (A.show ~column d) (function Ok ed -> last_editor := Some ed; f ed d | Error _ -> ())) in
        let select file (anchor : E.anchor) (head : E.pos) (by : E.by) =
          with_editor file (fun ed d ->
              (* The range of a place, by character, word or line (with its
                 end) *)
              let range_of p =
                let p = to_vscode d p in
                match by with
                | E.Char -> p, p
                | E.Word -> (match A.word_at d p with Some r -> r.start, r.stop | None -> p, p)
                | E.Line ->
                  { p with character = 0 },
                  if p.line + 1 < A.line_count d then { A.line = p.line + 1; character = 0 }
                  else { p with character = Jstr.length (A.line_text d p.line) } in
              let from = match anchor with
                | E.Editor -> let a, _ = A.selection ed in a, a
                | E.Place p -> range_of p in
              let to_ = range_of head in
              let anchor, head = if before (fst to_) (fst from) then snd from, fst to_ else fst from, snd to_ in
              A.set_selection ed anchor head;
              A.reveal ed { start = head; stop = head };
              let a, b = if before head anchor then head, anchor else anchor, head in
              note (Printf.sprintf "selected %s:%s-%s %s" (Jstr.to_string file) (show_position anchor) (show_position head)
                      (Jstr.to_string (A.text_in d { start = a; stop = b })))) in
        (* (tests, once the pages are there: the cursor on line 3, then
           texpresso.testEdit inserted, then the outline and the cache; then
           the clicks of test.sh, a listing of minted, LuaLaTeX) *)
        let tested = ref "" in
        let test = A.config_string "testEdit" in
        let insert edits = ignore (A.insert (A.uri doc) edits) in
        let end_document () =
          let text = Jstr.to_string (A.text doc) in
          let rec find i = if i + 14 > String.length text then String.length text
            else if String.sub text i 14 = {|\end{document}|} then i else find (i + 1) in
          A.position_at doc (find 0) in
        let ask_lualatex () =
          if bundle.luatex then begin
            tested := "lualatex";
            insert [ { A.line = 0; character = 0 }, "% !TEX program = lualatex\n" ]
          end else tested := "done" in
        (* (tests: completion, definitions, hover, the stack of the caret, a
           file of TEXINPUTS, the passes asked for; then the clicks of
           test.sh) *)
        let features () =
          let uri = A.uri doc in
          let at line character = { A.line; character } in
          let has l x = if List.exists (String.equal x) l then x else "no " ^ x in
          let ( let> ) = Fut.bind in
          let> l = A.completion_labels uri (at 3 4) in
          note (Printf.sprintf "complete \\sec: %s (%d)" (has l "section") (List.length l));
          let> l = A.completion_labels uri (at 2 8) in
          note (Printf.sprintf "complete \\begin{d: %s" (has l "document"));
          let> l = A.completion_labels uri (at 1 13) in
          note (Printf.sprintf "complete \\usepackage{m: %s" (has l "mystyle"));
          let ref_at = let t = Jstr.to_string (A.line_text doc 4) in
            let rec find i = if i + 5 > String.length t then 0 else if String.sub t i 5 = {|\ref{|} then i + 6 else find (i + 1) in
            find 0 in
          let> l = A.completion_labels uri (at 4 ref_at) in
          note (Printf.sprintf "complete \\ref{s: %s" (has l "sec:hello"));
          let> d = A.definition_targets uri (at 3 2) in
          note ("definition \\section: " ^ String.concat ", " (List.map (fun (k, p) -> k ^ ":" ^ show_position p) d));
          let> h = A.hover_texts uri (at 3 2) in
          note ("hover \\section: " ^ String.map (function '\n' -> ' ' | c -> c) (String.concat " " h));
          let> h = A.hover_texts uri (at 2 9) in
          note ("hover {document}: " ^ String.map (function '\n' -> ' ' | c -> c) (String.concat " " h));
          let style_at = let t = Jstr.to_string (A.line_text doc 4) in
            let rec find i = if i + 10 > String.length t then 0 else if String.sub t i 10 = {|\fromstyle|} then i + 1 else find (i + 1) in
            find 0 in
          let> d = A.definition_targets uri (at 4 style_at) in
          note ("definition \\fromstyle: " ^ String.concat ", " (List.map (fun (k, p) -> k ^ ":" ^ show_position p) d));
          let> s = ask P.Caret_stack in
          (match s with Some (P.Stack r) -> show_stack ~from:"caret" folder r | _ -> note "stack (caret): no answer");
          ignore (A.set_timeout 500 (fun () ->
              tested := "features done";
              note "features: done";
              post P.Run_passes));
          Fut.return () in
        let test_step text =
          let pages = Option.is_some (Jstr.find_sub ~sub:(Jstr.v "page(s)") (Jstr.v text)) in
          if test <> "" && pages && !tested = "" then begin
            tested := "cursor";
            let p = { A.line = 3; character = 12 } in
            A.set_selection editor p p
          end else if test <> "" && pages && !tested = "edit" then begin
            tested := "outline";
            Fut.await (A.symbols_text (A.uri doc)) (fun names ->
                note ("outline: " ^ names);
                post P.Count_cache)
          end else if test <> "" && !tested = "outline" && String.starts_with ~prefix:"cache:" text then begin
            tested := "features";
            ignore (features ())
          end else if test <> "" && pages && !tested = "minted" then begin
            note ("minted: " ^ text);
            ask_lualatex ()
          end else if test <> "" && pages && !tested = "lualatex" then begin
            (* (then XeLaTeX from the palette, over the file's LuaLaTeX) *)
            tested := "forced";
            note ("lualatex: " ^ text);
            A.execute_command "texpresso.startXelatex"
          end else if test <> "" && !tested = "forced" && text = "engine ready: XeLaTeX" then
            (* (the page again: its pages, not those of the run before) *)
            tested := "forced ready"
          else if test <> "" && pages && !tested = "forced ready" then begin
            tested := "done";
            note ("forced xelatex: " ^ text)
          end in
        let heard = function
          | P.Loaded ->
            note "loaded";
            post (P.Init { main; files = open_texts folder; app = Jstr.v (A.webview_uri p media ^ "/app/");
                           bundle = bundle.json; engine = !engine });
            post (P.Passes (passes_mode ()));
            send_editor ()
          | P.Need { id; paths; in_bundle } ->
            Fut.await (provide folder ~in_bundle paths) (fun file ->
                (match file with
                 | Some (path, P.Bytes b) when Filename.check_suffix (Jstr.to_string path) ".tex" ->
                   Js.Strings.replace sources (Jstr.to_string path) (Js.decode b)
                 | _ -> ());
                post (P.Provided { id; file }))
          | P.Reply { id; answer } -> answered id answer
          | P.Stack_clicked r ->
            show_stack ~from:"click" folder r;
            (* (tests: after a click, a double-click and a Ctrl-click on
               the pages, a listing of minted) *)
            if test <> "" && !tested = "features done" then begin
              tested := "minted";
              insert [ { A.line = 1; character = 0 }, "\\usepackage{minted}\n";
                       end_document (), "\\begin{minted}{python}\ndef f(x):\n    return x + 1\n\\end{minted}\n" ]
            end
          | P.Passes_running on ->
            note (if on then "passes: running" else "passes: settled");
            A.set_status (Lazy.force passes_status)
              (Some (if on then "$(sync~spin) Passes" else "$(sync) Passes"))
          | P.Log { level; text } ->
            A.append_line (Lazy.force output) (if level = "log" then text else level ^ ": " ^ text);
            note ("log: " ^ text)
          | P.Status text ->
            note text;
            test_step text;
            (* (what the view says, in the status bar: the pages, an error) *)
            A.set_status (Lazy.force status) (Some ("$(file-pdf) " ^ text))
          | P.Problems problems ->
            show_problems folder problems;
            note ("problems: " ^ String.concat " | " (List.map (fun (p : P.problem) ->
                Printf.sprintf "%s %s:%s %s" p.severity (Option.fold ~none:"?" ~some:Jstr.to_string p.file)
                  (Option.fold ~none:"?" ~some:string_of_int p.line) (Jstr.to_string p.message)) problems))
          | P.Outline sections -> outline_received folder sections
          | P.Mark m ->
            (match m with
             | Some (page, kind) ->
               note (Printf.sprintf "%s on page %d" kind (page + 1));
               (* (tests: the caret marked, the edit) *)
               if test <> "" && kind = "caret" && !tested = "cursor" then begin
                 tested := "edit";
                 Fut.await (A.insert (A.uri doc) [ end_document (), test ^ "\n" ]) (fun ok ->
                     note ("edit: " ^ string_of_bool ok))
               end
             | None -> ())
          | P.Go_to (file, pos) ->
            with_editor file (fun ed d ->
                let p = to_vscode d pos in
                A.set_selection ed p p;
                A.reveal ed { start = p; stop = p };
                note (Printf.sprintf "went to %s:%s" (Jstr.to_string file) (show_position p)))
          | P.Place_caret (file, pos) ->
            with_editor file (fun ed d ->
                let p = to_vscode d pos in
                let a, h = A.selection ed in
                let a, b = if before h a then h, a else a, h in
                let inside = before a b && not (before p a) && not (before b p) in
                if not inside then A.set_selection ed p p)
          | P.Select { file; anchor; head; by } -> select file anchor head by
          | P.Open_file file -> with_editor file (fun _ _ -> ())
          | P.Replace_selection (text, _) ->
            Option.iter (fun ed -> A.replace_selection ed text) (current_editor folder)
          | P.Edit action ->
            (* (in the editor, focused) *)
            Option.iter (fun ed ->
                Fut.await (A.show ~column (A.document ed)) (fun _ ->
                    A.command (match action with
                        | E.Cut -> "editor.action.clipboardCutAction" | E.Copy -> "editor.action.clipboardCopyAction"
                        | E.Paste -> "editor.action.clipboardPasteAction" | E.Undo -> "undo" | E.Redo -> "redo"
                        | E.Select_all -> "editor.action.selectAll")))
              (current_editor folder)
          | P.Focus -> Option.iter (fun ed -> ignore (A.show ~column (A.document ed))) (current_editor folder)
          | P.Open_uri uri -> A.open_external uri in
        A.on_message p (fun m -> Option.iter heard (P.decode_to_extension m));
        (* The cursor and the selection of the editor, marked on the pages *)
        let cursor_timer = ref None in
        let editor_changed () =
          Option.iter A.clear_timeout !cursor_timer;
          cursor_timer := Some (A.set_timeout 0 send_editor) in
        last_editor := Some editor;
        let on_selection = A.on_selection (fun ed -> if in_folder folder ed then last_editor := Some ed; editor_changed ()) in
        let on_active = A.on_active_editor (fun _ -> editor_changed ()) in
        (* The texts as they are edited: the changes at once (the engine
           holds those that come in bursts, worker.ml) *)
        let on_change = A.on_change (fun d changes ->
            match !panel, path_of folder (A.uri d) with
            | Some _, Some path when changes <> [] ->
              if A.same_document d doc
              && List.exists (fun (c : A.change) -> c.range.start.line <= magic_lines) changes then choose ();
              outline_sent ();
              if Hashtbl.mem as_text (Jstr.to_string path) then
                post (P.Patch { path; changes = List.map (fun ({ range = { start; stop }; text } : A.change) ->
                    { P.start_line = start.line; start_unit = start.character; stop_line = stop.line;
                      stop_unit = stop.character; text }) changes })
              else post (P.Files [ path, P.Text (A.text d) ])
            | _ -> ()) in
        A.on_dispose p (fun () -> List.iter A.dispose [ on_selection; on_active; on_change ])

(* The bundle of the setting texpresso.bundle, or the default one *)
let chosen_bundle (default, all) =
  match A.config_string "bundle" with
  | "" -> default
  | name ->
    match List.find_opt (fun (b : A.bundle) -> b.name = name) all with
    | Some b -> b
    | None ->
      A.error_message (Printf.sprintf "TeXpresso: no bundle %s in the extension (texpresso.bundle): %s" name default.title);
      default

let activate context =
  let bundles = A.read_bundles (A.join (A.extension_uri context) "media/app/bundle.json") in
  let show ?engine () = Fut.await bundles (function
      | Ok b -> show_pages ?engine context (chosen_bundle b)
      | Error e -> A.error_message ("TeXpresso: no engine in the extension (vscode/pack.sh): " ^ Jstr.to_string (Js_error.message e))) in
  A.subscribe context (A.disposable_of_diagnostics (Lazy.force diagnostics));
  A.subscribe context (A.disposable_of_status (Lazy.force status));
  A.subscribe context (A.disposable_of_output (Lazy.force output));
  A.subscribe context (A.document_symbols ~language:"latex" document_symbols);
  A.subscribe context (A.command_handler "texpresso.preview" (fun () -> show ()));
  A.subscribe context (A.command_handler "texpresso.startXelatex" (fun () -> show ~engine:"xelatex" ()));
  A.subscribe context (A.command_handler "texpresso.startLualatex" (fun () -> show ~engine:"lualatex" ()));
  A.subscribe context (A.command_handler "texpresso.stop" (fun () -> Option.iter A.dispose_panel !panel));
  A.subscribe context (A.command_handler "texpresso.showStack" show_caret_stack);
  A.subscribe context (A.command_handler "texpresso.runPasses" (fun () ->
      if Option.is_some !panel then post P.Run_passes else A.error_message "TeXpresso: show the pages first"));
  A.subscribe context (A.command_handler_json "texpresso.openPlace" (fun j ->
      match Json_value.string (Json_value.field j "uri") with
      | Some uri ->
        show_place ~bytes:true (A.parse_uri (Jstr.to_string uri))
          (Json_value.as_int (Json_value.field j "line")) (Json_value.as_int (Json_value.field j "column"))
      | None -> ()));
  A.subscribe context (A.disposable_of_status (Lazy.force passes_status));
  A.subscribe context (A.content_provider ~scheme:dist_scheme dist_text);
  A.subscribe context (A.completions ~language:"latex" ~triggers:[ "\\"; "{"; "," ]
                         (Vscode_complete.provide complete_env));
  A.subscribe context (A.definitions ~language:"latex" definitions);
  A.subscribe context (A.hovers ~language:"latex" hover);
  let usage = lazy (Fut.map (function Some b -> A.parse_json b | None -> Json_value.null)
                      (A.read_file (A.join (A.extension_uri context) "media/app/vendor/usage/usage.json"))) in
  usage_table := (fun () -> Lazy.force usage);
  (* (the tables of the hints, read from the extension's files) *)
  let hints = A.join (A.extension_uri context) "media/app/vendor/hints" in
  Hint_tables.set_reader (fun name ->
      Fut.map (Option.map Js.decode) (A.read_file (A.join hints (Jstr.to_string name))));
  if A.config_bool "openOnStart" then begin
    let rec go () = if Option.is_some (A.active_editor ()) then show () else ignore (A.set_timeout 200 go) in
    go ()
  end

let () = A.activate activate
