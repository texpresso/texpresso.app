(* VS Code runs a web extension in a function of module, exports and
   require (vscode_host.js) *)
external require : Jv.t -> Jv.t = "texpresso_vscode_require"
external host_module : unit -> Jv.t = "texpresso_vscode_module"

let vscode = require (Jv.of_string "vscode")
let ns k = Jv.get vscode k
let workspace = ns "workspace"
let window = ns "window"
let str = Jv.of_string
let call = Jv.call
let await p = Fut.of_promise ~ok:Fun.id p
let ignore_promise p = ignore (call p "then" [| Jv.callback ~arity:1 (fun _ -> Jv.undefined); Jv.callback ~arity:1 (fun _ -> Jv.undefined) |])
let truthy x = Jv.to_bool (call Jv.global "Boolean" [| x |])

type uri = Jv.t
type document = Jv.t
type editor = Jv.t
type folder = Jv.t
type column = Jv.t
type context = Jv.t
type disposable = Jv.t

type position = { line : int; character : int }
type range = { start : position; stop : position }

let position_js p = Jv.new' (ns "Position") [| Jv.of_int p.line; Jv.of_int p.character |]
let position_of j = { line = Jv.to_int (Jv.get j "line"); character = Jv.to_int (Jv.get j "character") }
let range_js r = Jv.new' (ns "Range") [| position_js r.start; position_js r.stop |]
let range_of j = { start = position_of (Jv.get j "start"); stop = position_of (Jv.get j "end") }

(* Text *)
let encoder = lazy (Jv.new' (Jv.get Jv.global "TextEncoder") [||])
let code_points text units = Utf.code_points ~stop:units text
let units text points = Utf.units_of_code_points text ~from:0 points
let utf8_length text = Utf.utf8_length text (Jstr.length text)
let units_of_bytes = Utf.units_of_bytes

(* The workspace *)
let join uri path = call (ns "Uri") "joinPath" [| uri; str path |]
let uri_key uri = Jv.to_string (call uri "toString" [||])
let parse_uri s = call (ns "Uri") "parse" [| str s |]
let config key = call (call workspace "getConfiguration" [| str "texpresso" |]) "get" [| str key |]
let config_string key = let v = config key in if truthy v then Jv.to_string v else ""
let config_bool key = truthy (config key)
(* A file of no workspace folder (opened alone, File > Open File): the
   directory of the first such file as its folder, with the files below it;
   one object per directory, as same_folder compares them *)
let loose_folders = Jv.new' (Jv.get Jv.global "Map") [||]
let is_loose f = truthy (Jv.get f "loose")
let folder_uri f = Jv.get f "uri"
let starts_with s prefix = Jv.to_bool (call s "startsWith" [| prefix |])
let folder_of uri =
  match Jv.to_option Fun.id (call workspace "getWorkspaceFolder" [| uri |]) with
  | Some f -> Some f
  | None when Jv.to_string (Jv.get uri "scheme") = "untitled" -> None
  | None ->
    let key = call uri "toString" [||] in
    let found = ref None in
    ignore (call loose_folders "forEach" [| Jv.callback ~arity:2 (fun f k ->
        if !found = None && starts_with key (call k "concat" [| str "/" |]) then found := Some f;
        Jv.undefined) |]);
    match !found with
    | Some f -> Some f
    | None ->
      let dir = join uri ".." in
      let f = Jv.obj [| "uri", dir; "loose", Jv.true' |] in
      ignore (call loose_folders "set" [| call dir "toString" [||]; f |]);
      Some f
let same_folder = Jv.strict_equal
let relative uri =
  match folder_of uri with
  | Some f when is_loose f ->
    let base = Jv.get (folder_uri f) "path" and path = Jv.get uri "path" in
    let n = Jv.to_int (Jv.get base "length") in
    let n = if starts_with (call base "slice" [| Jv.of_int (-1) |]) (str "/") then n else n + 1 in
    Jv.to_jstr (call path "slice" [| Jv.of_int n |])
  | _ -> Jv.to_jstr (call workspace "asRelativePath" [| uri; Jv.false' |])
let documents () = Jv.to_list Fun.id (Jv.get workspace "textDocuments")
let open_document uri = await (call workspace "openTextDocument" [| uri |])
let read_directory uri =
  Fut.map (function
      | Ok l -> List.map (fun e -> Jv.to_string (Jv.Jarray.get e 0), Jv.to_int (Jv.Jarray.get e 1)) (Jv.to_list Fun.id l)
      | Error _ -> [])
    (await (call (Jv.get workspace "fs") "readDirectory" [| uri |]))
(* findFiles searches the workspace folders only: below a loose folder,
   its directories read (at most 2000 files, 6 levels: it may be a home) *)
let loose_files folder =
  let skip = [ ".git"; "node_modules"; ".texpresso-status" ] in
  let rec go files = function
    | [] -> Fut.return (List.rev files)
    | _ when List.length files >= 2000 -> Fut.return (List.rev files)
    | (dir, depth) :: rest ->
      Fut.bind (read_directory dir) (fun entries ->
          let files, dirs = List.fold_left (fun (files, dirs) (name, kind) ->
              if List.mem name skip then files, dirs
              else if kind land 1 <> 0 then join dir name :: files, dirs
              else if kind land 2 <> 0 && depth < 6 then files, (join dir name, depth + 1) :: dirs
              else files, dirs) (files, []) entries in
          go files (rest @ List.rev dirs)) in
  go [] [ folder_uri folder, 0 ]
let find_files folder ~exclude =
  if is_loose folder then loose_files folder else
  Fut.map (function Ok l -> Jv.to_list Fun.id l | Error _ -> [])
    (await (call workspace "findFiles" [| Jv.new' (ns "RelativePattern") [| folder; str "**/*" |]; str exclude |]))
let read_file uri =
  Fut.map (function Ok b -> Some (Brr.Tarray.of_jv b) | Error _ -> None) (await (call (Jv.get workspace "fs") "readFile" [| uri |]))
let write_file uri text =
  ignore_promise (call (Jv.get workspace "fs") "writeFile" [| uri; call (Lazy.force encoder) "encode" [| str text |] |])
let insert uri edits =
  let edit = Jv.new' (ns "WorkspaceEdit") [||] in
  List.iter (fun (p, text) -> ignore (call edit "insert" [| uri; position_js p; str text |])) edits;
  Fut.map (function Ok b -> Jv.to_bool b | Error _ -> false) (await (call workspace "applyEdit" [| edit |]))
let listen target name f = call target name [| Jv.callback ~arity:1 (fun e -> f e; Jv.undefined) |]
let on_change f = listen workspace "onDidChangeTextDocument" (fun e -> f (Jv.get e "document"))
let on_selection f = listen window "onDidChangeTextEditorSelection" (fun e -> f (Jv.get e "textEditor"))
let on_active_editor f = listen window "onDidChangeActiveTextEditor" (fun e -> f (Jv.to_option Fun.id e))

(* Documents and editors *)
let uri d = Jv.get d "uri"
let text d = Jv.to_jstr (call d "getText" [||])
let text_to d p = Jv.to_jstr (call d "getText" [| range_js { start = { line = 0; character = 0 }; stop = p } |])
let text_in d r = Jv.to_jstr (call d "getText" [| range_js r |])
let line_count d = Jv.to_int (Jv.get d "lineCount")
let line_text d line = Jv.to_jstr (Jv.get (call d "lineAt" [| Jv.of_int line |]) "text")
let position_at d offset = position_of (call d "positionAt" [| Jv.of_int offset |])
let word_at d p = Option.map range_of (Jv.to_option Fun.id (call d "getWordRangeAtPosition" [| position_js p |]))
let same_document = Jv.strict_equal
let active_editor () = Jv.to_option Fun.id (Jv.get window "activeTextEditor")
let visible_editors () = Jv.to_list Fun.id (Jv.get window "visibleTextEditors")
let document e = Jv.get e "document"
let selection e = let s = Jv.get e "selection" in position_of (Jv.get s "anchor"), position_of (Jv.get s "active")
let set_selection e anchor head = Jv.set e "selection" (Jv.new' (ns "Selection") [| position_js anchor; position_js head |])
let reveal e r =
  ignore (call e "revealRange" [| range_js r; Jv.get (ns "TextEditorRevealType") "InCenterIfOutsideViewport" |])
let column e = Jv.get e "viewColumn"
let show ?column d =
  let options = Jv.obj [| "preserveFocus", Jv.false' |] in
  Option.iter (fun c -> Jv.set options "viewColumn" c) column;
  await (call window "showTextDocument" [| d; options |])
let replace_selection e text =
  ignore_promise (call e "edit" [| Jv.callback ~arity:1 (fun b ->
      ignore (call b "replace" [| Jv.get e "selection"; Jv.of_jstr text |]); Jv.undefined) |])
let command name = ignore_promise (call (ns "commands") "executeCommand" [| str name |])
let symbols_text uri =
  let rec names l = String.concat ", " (List.map (fun s ->
      let children = Jv.to_list Fun.id (Jv.get s "children") in
      Jv.to_string (Jv.get s "name") ^ (if List.is_empty children then "" else " (" ^ names children ^ ")")) l) in
  Fut.map (function Ok l when Jv.is_some l -> names (Jv.to_list Fun.id l) | _ -> "")
    (await (call (ns "commands") "executeCommand" [| str "vscode.executeDocumentSymbolProvider"; uri |]))
let error_message text = ignore (call window "showErrorMessage" [| str text |])
let open_external uri = ignore_promise (call (Jv.get vscode "env") "openExternal" [| call (ns "Uri") "parse" [| Jv.of_jstr uri |] |])

(* Problems *)
type severity = Error | Warning | Information
type diagnostics = Jv.t
let diagnostics name = call (ns "languages") "createDiagnosticCollection" [| str name |]
let set_diagnostics d files =
  ignore (call d "clear" [||]);
  List.iter (fun (uri, l) ->
      ignore (call d "set" [| uri; Jv.of_list (fun (r, message, severity) ->
          let d = Jv.new' (ns "Diagnostic")
              [| range_js r; Jv.of_jstr message;
                 Jv.get (ns "DiagnosticSeverity") (match severity with Error -> "Error" | Warning -> "Warning" | Information -> "Information") |] in
          Jv.set d "source" (str "TeXpresso");
          d) l |])) files
let disposable_of_diagnostics d = d

(* The status bar *)
type status = Jv.t
let status_item ~command =
  let s = call window "createStatusBarItem" [| Jv.get (ns "StatusBarAlignment") "Left" |] in
  Jv.set s "command" (str command);
  s
let set_status s = function
  | Some text -> Jv.set s "text" (str text); ignore (call s "show" [||])
  | None -> ignore (call s "hide" [||])
let disposable_of_status s = s

(* Symbols *)
type symbol_kind = Module | Object
type symbol = { name : Jstr.t; detail : string; kind : symbol_kind; range : range; head : range; children : symbol list }
let rec symbol_js s =
  let j = Jv.new' (ns "DocumentSymbol")
      [| Jv.of_jstr s.name; str s.detail; Jv.get (ns "SymbolKind") (match s.kind with Module -> "Module" | Object -> "Object");
         range_js s.range; range_js s.head |] in
  Jv.set j "children" (Jv.of_list symbol_js s.children);
  j
let document_symbols ~language f =
  call (ns "languages") "registerDocumentSymbolProvider"
    [| Jv.obj [| "language", str language |];
       Jv.obj [| "provideDocumentSymbols", Jv.callback ~arity:1 (fun d ->
           Fut.to_promise ~ok:(Jv.of_list symbol_js) (Fut.map Result.ok (f d))) |] |]

(* A webview panel *)
type panel = Jv.t
let panel view_type ~title ~resources =
  call window "createWebviewPanel"
    [| str view_type; str title; Jv.get (ns "ViewColumn") "Beside";
       Jv.obj [| "enableScripts", Jv.true'; "retainContextWhenHidden", Jv.true';
                 "localResourceRoots", Jv.of_list Fun.id resources |] |]
let webview p = Jv.get p "webview"
let webview_uri p uri = uri_key (call (webview p) "asWebviewUri" [| uri |])
let csp_source p = Jv.to_string (Jv.get (webview p) "cspSource")
let set_html p html = Jv.set (webview p) "html" (str html)
let post p m = ignore (call (webview p) "postMessage" [| m |])
let on_message p f = ignore (listen (webview p) "onDidReceiveMessage" f)
let on_dispose p f = ignore (listen p "onDidDispose" (fun _ -> f ()))
let reveal_panel p = ignore (call p "reveal" [| Jv.get (ns "ViewColumn") "Beside" |])

(* The bundle *)
type bundle = { json : Jv.t; luatex : bool; origins : string list }
let read_bundle uri =
  Fut.map (Result.map (fun bytes ->
      let text = call (Jv.new' (Jv.get Jv.global "TextDecoder") [||]) "decode" [| bytes |] in
      let json = call (Jv.get Jv.global "JSON") "parse" [| text |] in
      let origins =
        Jv.to_list Fun.id (call (Jv.get Jv.global "Object") "values" [| json |])
        |> List.filter_map (fun v ->
            if not (Jstr.equal (Jv.typeof v) (Jstr.v "string")) then None
            else match Jv.new' (Jv.get Jv.global "URL") [| v |] with
              | u -> Some (Jv.to_string (Jv.get u "origin"))
              | exception Jv.Error _ -> None)
        |> List.sort_uniq compare in
      { json; luatex = truthy (Jv.get json "luatexFormat"); origins }))
    (await (call (Jv.get workspace "fs") "readFile" [| uri |]))

(* The extension *)
let extension_uri c = Jv.get c "extensionUri"
let subscribe c d = ignore (call (Jv.get c "subscriptions") "push" [| d |])
let command_handler name f =
  call (ns "commands") "registerCommand" [| str name; Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined) |]
let activate f =
  Jv.set (Jv.get (host_module ()) "exports") "activate" (Jv.callback ~arity:1 (fun c -> f c; Jv.undefined))

type timer = Jv.t
let set_timeout ms f = call Jv.global "setTimeout" [| Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined); Jv.of_int ms |]
let clear_timeout t = ignore (call Jv.global "clearTimeout" [| t |])
