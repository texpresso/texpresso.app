(* The VS Code extension of TeXpresso (an experiment, vscode/,
   media/extension.js): a web extension (no Node), whose webview runs the
   app's engine (JSPI) and draws the pages (vscode_view.ml, media/view.js).
   The extension sends it the files of the workspace folder, and the texts
   as they are edited; it shows the cursor of the editor on the pages, the
   source of a place clicked, the problems of a run and its outline.

   The engine is the extension's (media/app/, vscode/pack.sh), with its
   bundle of TeX Live files (media/app/bundle.json), whose files come from
   where it says (the app's bucket, any origin may read it), kept by the
   webview. *)

(* VS Code runs a web extension in a function of module, exports and
   require (vscode_host.js) *)
external require : Jv.t -> Jv.t = "texpresso_vscode_require"
external host_module : unit -> Jv.t = "texpresso_vscode_module"

let vscode = require (Jv.of_string "vscode")
let ns path = List.fold_left Jv.get vscode path
let workspace = Jv.get vscode "workspace"
let window = Jv.get vscode "window"
let str = Jv.of_string
let obj = Jv.obj
let call = Jv.call
let await p = Fut.of_promise ~ok:Fun.id p
let truthy x = Jv.to_bool (Jv.call Jv.global "Boolean" [| x |])
let to_list = Jv.to_list Fun.id
let ignore_promise p = ignore (Jv.call p "catch" [| Jv.callback ~arity:1 (fun _ -> Jv.undefined) |])
let set_timeout ms f = Jv.call Jv.global "setTimeout" [| Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined); Jv.of_int ms |]
let clear_timeout t = ignore (Jv.call Jv.global "clearTimeout" [| t |])
let position line character = Jv.new' (Jv.get vscode "Position") [| Jv.of_int line; Jv.of_int character |]
let range a b = Jv.new' (Jv.get vscode "Range") [| a; b |]
let config key = call (call workspace "getConfiguration" [| str "texpresso" |]) "get" [| str key |]
let folder_of uri = call workspace "getWorkspaceFolder" [| uri |]
let relative uri = Jv.to_string (call workspace "asRelativePath" [| uri; Jv.false' |])
let line_text doc line = Jv.get (call doc "lineAt" [| Jv.of_int line |]) "text"
let line_count doc = Jv.to_int (Jv.get doc "lineCount")

(* What the view said, for the tests (a web extension writes in the
   workspace only) *)
let log = Buffer.create 256
let set_status text folder =
  Buffer.add_string log (text ^ "\n");
  if Jv.is_some folder && truthy (config "openOnStart") then
    let bytes = call (Jv.new' (Jv.get Jv.global "TextEncoder") [||]) "encode" [| str (Buffer.contents log) |] in
    ignore_promise (call (Jv.get workspace "fs") "writeFile"
                      [| call (ns [ "Uri" ]) "joinPath" [| Jv.get folder "uri"; str ".texpresso-status" |]; bytes |])

(* Columns: VS Code counts UTF-16 units, the tags code points, the engine
   bytes (from 1) *)
let chars text = Jv.call (Jv.get Jv.global "Array") "from" [| text |]
let code_points text units = Jv.to_int (Jv.get (chars (call text "slice" [| Jv.of_int 0; Jv.of_int units |])) "length")
let units text points =
  Jv.to_int (Jv.get (call (call (chars text) "slice" [| Jv.of_int 0; Jv.of_int points |]) "join" [| str "" |]) "length")
let utf8 text = Jv.to_int (Jv.get (call (Jv.new' (Jv.get Jv.global "TextEncoder") [||]) "encode" [| text |]) "length")
let units_of_bytes text bytes =
  let cs = chars text in
  let rec go k n i =
    if k >= Jv.Jarray.length cs || n >= bytes then i
    else let c = Jv.Jarray.get cs k in
      go (k + 1) (n + utf8 c) (i + Jv.to_int (Jv.get c "length")) in
  go 0 0 0

(* The problems of the engine, as VS Code's *)
let diagnostics = ref Jv.undefined
(* What the view says last (in the status bar) *)
let status = ref Jv.undefined

let show_problems folder problems =
  let by_file = Hashtbl.create 8 and files = ref [] in
  to_list problems |> List.iter (fun p ->
      if truthy (Jv.get p "path") && truthy (Jv.get p "line") then begin
        let uri = call (ns [ "Uri" ]) "joinPath" [| Jv.get folder "uri"; Jv.get p "path" |] in
        let key = Jv.to_string (call uri "toString" [||]) in
        let doc = to_list (Jv.get workspace "textDocuments")
                  |> List.find_opt (fun d -> Jv.to_string (call (Jv.get d "uri") "toString" [||]) = key) in
        let line = Jv.to_int (Jv.get p "line") - 1 in
        let text = match doc with Some d when line < line_count d -> line_text d line | _ -> str "" in
        let column = Jv.get p "column" in
        let start = if truthy column then units_of_bytes text (Jv.to_int column - 1) else 0 in
        let stop = if truthy column then start + 1 else Jv.to_int (Jv.get text "length") in
        let severity = Jv.get (ns [ "DiagnosticSeverity" ]) (match Jv.to_string (Jv.get p "severity") with
            | "error" -> "Error" | "warning" -> "Warning" | _ -> "Information") in
        let d = Jv.new' (Jv.get vscode "Diagnostic")
            [| range (position line start) (position line stop); Jv.get p "message"; severity |] in
        Jv.set d "source" (str "TeXpresso");
        if not (Hashtbl.mem by_file key) then (Hashtbl.add by_file key (uri, ref []); files := key :: !files);
        let _, l = Hashtbl.find by_file key in
        l := d :: !l
      end);
  ignore (call !diagnostics "clear" [||]);
  List.iter (fun key ->
      let uri, l = Hashtbl.find by_file key in
      ignore (call !diagnostics "set" [| uri; Jv.of_list Fun.id (List.rev !l) |])) !files

(* The outline of the last run (the sections as TeX ran them); while an
   edit is compiled, the symbols wait for the next one (3 s at most) *)
let outline = ref (Jv.undefined, [])
let outline_next : (unit Fut.t * (unit -> unit)) option ref = ref None
let outline_sent () =
  if Option.is_none !outline_next then begin
    let f, set = Fut.create () in
    let set_once = let done_ = ref false in fun () -> if not !done_ then (done_ := true; set ()) in
    outline_next := Some (f, set_once)
  end
let outline_received folder entries =
  outline := (folder, to_list entries);
  Option.iter (fun (_, set) -> set ()) !outline_next;
  outline_next := None
let outline_wait () = match !outline_next with
  | None -> Fut.return ()
  | Some (f, set) -> ignore (set_timeout 3000 set); f

let document_symbols doc =
  Fut.map (fun () ->
      let folder, entries = !outline in
      if not (Jv.strict_equal (folder_of (Jv.get doc "uri")) folder) then Jv.Jarray.create 0
      else begin
        let path = relative (Jv.get doc "uri") and count = line_count doc in
        let line e = Jv.to_int (Jv.get e "line") and level e = Jv.to_int (Jv.get e "level") in
        let entries = List.filter (fun e -> Jv.to_string (Jv.get e "path") = path && line e <= count) entries in
        let start e = position (line e - 1) (units (line_text doc (line e - 1)) (Jv.to_int (Jv.get e "column"))) in
        let last = Jv.get (Jv.get (call doc "lineAt" [| Jv.of_int (count - 1) |]) "range") "end" in
        (* Each entry up to the next one of its level or above; nested in
           the one above it *)
        let roots = Jv.Jarray.create 0 in
        let rec go stack = function
          | [] -> ()
          | e :: rest ->
            let stop = match List.find_opt (fun f -> level f <= level e) rest with Some f -> start f | None -> last in
            let at = start e in
            let head_end = Jv.get (Jv.get (call doc "lineAt" [| Jv.get at "line" |]) "range") "end" in
            let head = range at head_end in
            let kind = Jv.get e "kind" in
            let title = Jv.get e "title" in
            let symbol = Jv.new' (Jv.get vscode "DocumentSymbol")
                [| (if truthy title then title else kind); kind;
                   Jv.get (ns [ "SymbolKind" ]) (if Jv.to_string kind = "frame" then "Object" else "Module");
                   range at (if Jv.to_bool (call stop "isBefore" [| head_end |]) then head_end else stop); head |] in
            let stack = List.filter (fun (l, _) -> l < level e) stack in
            let parent = match stack with (_, s) :: _ -> Jv.get s "children" | [] -> roots in
            ignore (call parent "push" [| symbol |]);
            go ((level e, symbol) :: stack) rest in
        go [] entries;
        roots
      end) (outline_wait ())

(* A place of the pages clicked: in the editor *)
let reveal folder column place =
  let path = Jv.get place "path" in
  ignore (Fut.bind (await (call workspace "openTextDocument" [| call (ns [ "Uri" ]) "joinPath" [| Jv.get folder "uri"; path |] |]))
            (function
              | Error _ -> Fut.return ()
              | Ok doc ->
                let line = min (Jv.to_int (Jv.get place "line") - 1) (line_count doc - 1) in
                let pos = position line (units (line_text doc line) (Jv.to_int (Jv.get place "column"))) in
                Fut.map (function
                    | Error _ -> ()
                    | Ok editor ->
                      Jv.set editor "selection" (Jv.new' (Jv.get vscode "Selection") [| pos; pos |]);
                      ignore (call editor "revealRange" [| range pos pos; Jv.get (ns [ "TextEditorRevealType" ]) "InCenterIfOutsideViewport" |]);
                      set_status (Printf.sprintf "revealed %s:%d:%d" (Jv.to_string path) (line + 1) (Jv.to_int (Jv.get pos "character"))) folder)
                  (await (call window "showTextDocument" [| doc; obj [| "viewColumn", column; "preserveFocus", Jv.false' |] |]))))

(* The files of the folder: the texts of those open, the contents of the
   others *)
let read_files folder =
  let put = obj [||] in
  Fut.bind (await (call workspace "findFiles"
                     [| Jv.new' (Jv.get vscode "RelativePattern") [| folder; str "**/*" |];
                        str "**/{.git,node_modules,.texpresso-status}/**" |])) (function
      | Error _ -> Fut.return put
      | Ok uris ->
        let rec go = function
          | [] -> Fut.return put
          | uri :: rest ->
            let path = relative uri and key = Jv.to_string (call uri "toString" [||]) in
            match to_list (Jv.get workspace "textDocuments")
                  |> List.find_opt (fun d -> Jv.to_string (call (Jv.get d "uri") "toString" [||]) = key) with
            | Some d -> Jv.set put path (call d "getText" [||]); go rest
            | None ->
              Fut.bind (await (call (Jv.get workspace "fs") "readFile" [| uri |])) (fun r ->
                  (match r with Ok b -> Jv.set put path b | Error _ -> ()); go rest) in
        go (to_list uris))

(* (scripts and styles: the extension's; the bundle's hosts, read only) *)
let page_html ~web ~src ~data =
  Printf.sprintf {|<!doctype html><html><head><meta charset="utf-8">
<meta http-equiv="Content-Security-Policy" content="default-src 'none'; img-src %s blob: data:; style-src %s 'unsafe-inline'; font-src %s blob: data:; script-src %s 'wasm-unsafe-eval' blob:; worker-src blob: %s; connect-src %s %s blob: data:;">
<style>
  html, body { height: 100%%; margin: 0; }
  body { display: flex; flex-direction: column; background: #8a8a8a; }
  #pages { position: relative; flex: 1; overflow: auto; padding: 16px; display: flex; flex-direction: column; align-items: safe center; gap: 16px; }
  #pages .page { flex: none; position: relative; background: white; box-shadow: 0 1px 4px rgba(0,0,0,.3); user-select: none; }
  #pages .page canvas { display: block; width: 100%% !important; height: 100%% !important; }
</style></head><body><div id="pages" tabindex="-1"></div>
<script type="module" src="%s"></script></body></html>|} src src src src src src data (web "media/view.js")

let panel = ref Jv.null
let post m = if Jv.is_some !panel then ignore (call (Jv.get !panel "webview") "postMessage" [| obj m |])
let subscribe context d = ignore (call (Jv.get context "subscriptions") "push" [| d |])
let error_message text = ignore (call window "showErrorMessage" [| str text |])

(* The bundle of the engine (as the BUNDLES of the app's config.js) *)
let read_bundle context =
  let uri = call (ns [ "Uri" ]) "joinPath" [| Jv.get context "extensionUri"; str "media/app/bundle.json" |] in
  Fut.map (Result.map (fun bytes ->
      let text = call (Jv.new' (Jv.get Jv.global "TextDecoder") [||]) "decode" [| bytes |] in
      Jv.call (Jv.get Jv.global "JSON") "parse" [| text |]))
    (await (call (Jv.get workspace "fs") "readFile" [| uri |]))

(* The origins of its addresses (for the CSP of the webview) *)
let bundle_origins bundle =
  to_list (call (Jv.get Jv.global "Object") "values" [| bundle |])
  |> List.filter_map (fun v ->
      if Jv.to_string (Jv.typeof v |> Jv.of_jstr) <> "string" then None
      else match Jv.new' (Jv.get Jv.global "URL") [| v |] with
        | u -> Some (Jv.to_string (Jv.get u "origin"))
        | exception Jv.Error _ -> None)
  |> List.sort_uniq compare

(* The engine a document asks for: "% !TEX program = lualatex" (or
   TS-program) in its first 20 lines, as in the app (app_engine.ml);
   XeLaTeX otherwise, and when the bundle has no format for LuaLaTeX *)
let magic_re = lazy (Jv.new' (Jv.get Jv.global "RegExp")
                       [| str {|^%\s*!TEX\s+(?:TS-)?program\s*=\s*(\w+)|}; str "im" |])
let engine_of bundle doc =
  let first = call (call (call doc "getText" [||]) "split" [| str "\n"; Jv.of_int 20 |]) "join" [| str "\n" |] in
  let m = call (Lazy.force magic_re) "exec" [| first |] in
  let asked = if Jv.is_null m then "" else String.lowercase_ascii (Jv.to_string (Jv.Jarray.get m 1)) in
  match asked with
  | "lualatex" | "luatex" when truthy (Jv.get bundle "luatexFormat") -> "luatex", None
  | "lualatex" | "luatex" -> "xetex", Some "LuaLaTeX is not available with the bundle of the extension: XeLaTeX"
  | _ -> "xetex", None

let show_pages context bundle =
  let editor = Jv.get window "activeTextEditor" in
  let doc = if Jv.is_some editor then Jv.get editor "document" else Jv.undefined in
  let folder = if Jv.is_some doc then folder_of (Jv.get doc "uri") else Jv.undefined in
  if Jv.is_none folder then error_message "TeXpresso: open a .tex file of a workspace folder"
  else
    let main = relative (Jv.get doc "uri") in
    if Jv.is_some !panel then ignore (call !panel "reveal" [| Jv.get (ns [ "ViewColumn" ]) "Beside" |])
    else begin
      let extension_uri = Jv.get context "extensionUri" in
      let p = call window "createWebviewPanel"
          [| str "texpresso.pages"; str ("TeXpresso: " ^ main); Jv.get (ns [ "ViewColumn" ]) "Beside";
             obj [| "enableScripts", Jv.true'; "retainContextWhenHidden", Jv.true';
                    "localResourceRoots", Jv.of_list Fun.id [ call (ns [ "Uri" ]) "joinPath" [| extension_uri; str "media" |] ] |] |] in
      panel := p;
      let webview = Jv.get p "webview" in
      let web path = Jv.to_string (call (call webview "asWebviewUri" [| call (ns [ "Uri" ]) "joinPath" [| extension_uri; str path |] |]) "toString" [||]) in
      let html = str (page_html ~web ~src:(Jv.to_string (Jv.get webview "cspSource")) ~data:(String.concat " " (bundle_origins bundle))) in
      Jv.set webview "html" html;
      (* The engine of the main file; another one asked: the page again,
         with it *)
      let engine = ref "" in
      let choose () =
        let e, note = engine_of bundle doc in
        Option.iter (fun n -> set_status n folder) note;
        let changed = !engine <> "" && e <> !engine in
        engine := e;
        if changed && Jv.is_some !panel then begin
          outline_sent ();
          Jv.set webview "html" (str "");
          Jv.set webview "html" html
        end in
      choose ();
      ignore (call p "onDidDispose" [| Jv.callback ~arity:1 (fun _ ->
          panel := Jv.null; ignore (call !status "hide" [||]); ignore (call !diagnostics "clear" [||]); Jv.undefined) |]);
      (* The cursor of the editor, marked on the pages *)
      let column = Jv.get editor "viewColumn" in
      let send_cursor ed =
        if Jv.is_some !panel && Jv.is_some ed && Jv.strict_equal (folder_of (Jv.get (Jv.get ed "document") "uri")) folder then begin
          let d = Jv.get ed "document" and pos = Jv.get (Jv.get ed "selection") "active" in
          let line = Jv.to_int (Jv.get pos "line") and character = Jv.to_int (Jv.get pos "character") in
          post [| "type", str "cursor"; "path", str (relative (Jv.get d "uri"));
                  "line", Jv.of_int (line + 1); "column", Jv.of_int (code_points (line_text d line) character);
                  "offset", Jv.of_int (utf8 (call d "getText" [| range (position 0 0) pos |])) |]
        end in
      (* (tests, once the pages are there: the cursor on line 3, then
         texpresso.testEdit inserted, then the outline and the cache) *)
      let tested = ref "" in
      let insert edits =
        let edit = Jv.new' (Jv.get vscode "WorkspaceEdit") [||] in
        List.iter (fun (at, text) -> ignore (call edit "insert" [| Jv.get doc "uri"; at; str text |])) edits;
        ignore_promise (call workspace "applyEdit" [| edit |]) in
      (* (after minted: LuaLaTeX asked for, when the bundle has it) *)
      let ask_lualatex () =
        if truthy (Jv.get bundle "luatexFormat") then begin
          tested := "lualatex";
          insert [ position 0 0, "% !TEX program = lualatex\n" ]
        end else tested := "done" in
      let test_step text =
        let test = config "testEdit" in
        let pages = Jv.to_bool (call (str text) "includes" [| str "page(s)" |]) in
        if truthy test && pages && !tested = "" then begin
          tested := "cursor";
          let pos = position 2 12 in
          Jv.set editor "selection" (Jv.new' (Jv.get vscode "Selection") [| pos; pos |])
        end else if truthy test && pages && !tested = "edit" then begin
          tested := "outline";
          let rec names s =
            let children = to_list (Jv.get s "children") in
            Jv.to_string (Jv.get s "name")
            ^ (if children = [] then "" else " (" ^ String.concat ", " (List.map names children) ^ ")") in
          Fut.await (await (call (ns [ "commands" ]) "executeCommand" [| str "vscode.executeDocumentSymbolProvider"; Jv.get doc "uri" |]))
            (fun r ->
               let list = match r with Ok l when Jv.is_some l -> to_list l | _ -> [] in
               set_status ("outline: " ^ String.concat ", " (List.map names list)) folder;
               post [| "type", str "cache" |])
        end else if truthy test && pages && !tested = "minted" then begin
          set_status ("minted: " ^ text) folder;
          ask_lualatex ()
        end else if truthy test && pages && !tested = "lualatex" then begin
          tested := "done";
          set_status ("lualatex: " ^ text) folder
        end else if truthy test && String.length text >= 5 && String.sub text 0 5 = "caret" && !tested = "cursor" then begin
          tested := "edit";
          let text_doc = Jv.to_jstr (call doc "getText" [||]) in
          let stop = Jv.to_int (call (Jv.of_jstr text_doc) "indexOf" [| str {|\end{document}|} |]) in
          let edit = Jv.new' (Jv.get vscode "WorkspaceEdit") [||] in
          ignore (call edit "insert" [| Jv.get doc "uri"; call doc "positionAt" [| Jv.of_int stop |]; str (Jv.to_string test ^ "\n") |]);
          Fut.await (await (call workspace "applyEdit" [| edit |])) (fun r ->
              set_status ("edit: " ^ (match r with Ok b -> string_of_bool (Jv.to_bool b) | Error _ -> "false")) folder)
        end in
      ignore (call webview "onDidReceiveMessage" [| Jv.callback ~arity:1 (fun m ->
          (match Jv.to_string (Jv.get m "type") with
           | "loaded" ->
             set_status "loaded" folder;
             Fut.await (read_files folder) (fun files ->
                 post [| "type", str "init"; "main", str main; "files", files; "app", str (web "media/app" ^ "/"); "bundle", bundle;
                         "engine", str !engine |];
                 send_cursor (Jv.get window "activeTextEditor"))
           | "reveal" ->
             reveal folder column m;
             (* (tests, after the click: a listing of minted) *)
             if truthy (config "testEdit") && !tested = "outline" then begin
               tested := "minted";
               let stop = Jv.to_int (call (call doc "getText" [||]) "indexOf" [| str {|\end{document}|} |]) in
               insert [ position 1 0, "\\usepackage{minted}\n";
                        call doc "positionAt" [| Jv.of_int stop |],
                        "\\begin{minted}{python}\ndef f(x):\n    return x + 1\n\\end{minted}\n" ]
             end
           | "outline" -> outline_received folder (Jv.get m "entries")
           | "problems" ->
             let problems = Jv.get m "problems" in
             show_problems folder problems;
             set_status ("problems: " ^ String.concat " | " (List.map (fun p ->
                 Printf.sprintf "%s %s:%s %s" (Jv.to_string (Jv.get p "severity")) (Jv.to_string (Jv.call Jv.global "String" [| Jv.get p "path" |]))
                   (Jv.to_string (Jv.call Jv.global "String" [| Jv.get p "line" |])) (Jv.to_string (Jv.get p "message")))
                 (to_list problems))) folder
           | "status" ->
             let text = Jv.to_string (Jv.get m "text") in
             set_status text folder;
             test_step text;
             (* (what the view says, in the status bar: the pages, an error) *)
             Jv.set !status "text" (str ("$(file-pdf) " ^ text));
             ignore (call !status "show" [||])
           | _ -> ());
          Jv.undefined) |]);
      let cursor_timer = ref Jv.undefined in
      subscribe context (call window "onDidChangeTextEditorSelection" [| Jv.callback ~arity:1 (fun e ->
          clear_timeout !cursor_timer;
          cursor_timer := set_timeout 50 (fun () -> send_cursor (Jv.get e "textEditor"));
          Jv.undefined) |]);
      (* The texts as they are edited *)
      let timer = ref Jv.undefined and changed = ref [] in
      subscribe context (call workspace "onDidChangeTextDocument" [| Jv.callback ~arity:1 (fun e ->
          let d = Jv.get e "document" in
          if Jv.is_some !panel && Jv.strict_equal (folder_of (Jv.get d "uri")) folder then begin
            let path = relative (Jv.get d "uri") in
            changed := (path, d) :: List.remove_assoc path !changed;
            clear_timeout !timer;
            timer := set_timeout 50 (fun () ->
                if Jv.strict_equal d doc then choose ();
                let put = obj [||] in
                List.iter (fun (path, d) -> Jv.set put path (call d "getText" [||])) !changed;
                changed := [];
                outline_sent ();
                post [| "type", str "files"; "put", put |])
          end;
          Jv.undefined) |])
    end

let activate context =
  let bundle = read_bundle context in
  let show () = Fut.await bundle (function
      | Ok b -> show_pages context b
      | Error e -> error_message ("TeXpresso: no engine in the extension (vscode/pack.sh): " ^ Jstr.to_string (Jv.Error.message e))) in
  diagnostics := call (Jv.get vscode "languages") "createDiagnosticCollection" [| str "texpresso" |];
  status := call window "createStatusBarItem" [| Jv.get (ns [ "StatusBarAlignment" ]) "Left" |];
  Jv.set !status "command" (str "texpresso.preview");
  subscribe context !diagnostics;
  subscribe context !status;
  subscribe context (call (Jv.get vscode "languages") "registerDocumentSymbolProvider"
                       [| obj [| "language", str "latex" |];
                          obj [| "provideDocumentSymbols", Jv.callback ~arity:1 (fun doc ->
                              Fut.to_promise ~ok:Fun.id (Fut.map Result.ok (document_symbols doc))) |] |]);
  subscribe context (call (ns [ "commands" ]) "registerCommand"
                       [| str "texpresso.preview"; Jv.callback ~arity:1 (fun _ -> show (); Jv.undefined) |]);
  if truthy (config "openOnStart") then begin
    let rec go () = if Jv.is_some (Jv.get window "activeTextEditor") then show () else ignore (set_timeout 200 go) in
    go ()
  end

let () =
  let exports = Jv.get (host_module ()) "exports" in
  Jv.set exports "activate" (Jv.callback ~arity:1 (fun context -> activate context; Jv.undefined))
