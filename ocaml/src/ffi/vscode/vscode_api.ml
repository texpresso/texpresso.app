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
let config_json ~section key =
  Json_value.of_json (call (call workspace "getConfiguration" [| str section |]) "get" [| str key |])
let uri_path uri = Jv.to_string (Jv.get uri "path")
let uri_scheme uri = Jv.to_string (Jv.get uri "scheme")
let with_path uri path = call uri "with" [| Jv.obj [| "path", str path |] |]
let parse_json (bytes : Brr.Tarray.uint8) =
  let text = Jv.to_jstr (call (Jv.new' (Jv.get Jv.global "TextDecoder") [||]) "decode" [| Brr.Tarray.to_jv bytes |]) in
  Option.value (Json_value.parse text) ~default:Json_value.null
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
  (* (not an unsaved file, nor the version of a file in git, an output...) *)
  | None when not (List.exists (String.equal (Jv.to_string (Jv.get uri "scheme"))) [ "file"; "vscode-remote"; "vscode-vfs" ]) -> None
  | None ->
    let key = call uri "toString" [||] in
    let found = ref None in
    ignore (call loose_folders "forEach" [| Jv.callback ~arity:2 (fun f k ->
        if Option.is_none !found && starts_with key (call k "concat" [| str "/" |]) then found := Some f;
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
let read_file uri =
  Fut.map (function Ok b -> Some (Brr.Tarray.of_jv b) | Error _ -> None) (await (call (Jv.get workspace "fs") "readFile" [| uri |]))
let write_file uri text =
  ignore_promise (call (Jv.get workspace "fs") "writeFile" [| uri; call (Lazy.force encoder) "encode" [| str text |] |])
let insert uri edits =
  let edit = Jv.new' (ns "WorkspaceEdit") [||] in
  List.iter (fun (p, text) -> ignore (call edit "insert" [| uri; position_js p; str text |])) edits;
  Fut.map (function Ok b -> Jv.to_bool b | Error _ -> false) (await (call workspace "applyEdit" [| edit |]))
let listen target name f = call target name [| Jv.callback ~arity:1 (fun e -> f e; Jv.undefined) |]
type change = { range : range; text : Jstr.t }
let on_change f = listen workspace "onDidChangeTextDocument" (fun e ->
    f (Jv.get e "document")
      (Jv.to_list (fun c -> { range = range_of (Jv.get c "range"); text = Jv.to_jstr (Jv.get c "text") })
         (Jv.get e "contentChanges")))
let on_selection f = listen window "onDidChangeTextEditorSelection" (fun e -> f (Jv.get e "textEditor"))
let on_active_editor f = listen window "onDidChangeActiveTextEditor" (fun e -> f (Jv.to_option Fun.id e))
(* The changes of the files below a folder (outside the workspace too, from
   its directory) *)
type watch = Created | Changed | Deleted
let watch folder f =
  let base = if is_loose folder then folder_uri folder else folder in
  let w = call workspace "createFileSystemWatcher" [| Jv.new' (ns "RelativePattern") [| base; str "**/*" |] |] in
  List.iter (fun (name, kind) -> ignore (listen w name (fun uri -> f kind uri)))
    [ "onDidCreate", Created; "onDidChange", Changed; "onDidDelete", Deleted ];
  w
let watch_uri uri ~recursive f =
  let w = call workspace "createFileSystemWatcher"
      [| Jv.new' (ns "RelativePattern") [| uri; str (if recursive then "**/*" else "*") |] |] in
  List.iter (fun (name, kind) -> ignore (listen w name (fun uri -> f kind uri)))
    [ "onDidCreate", Created; "onDidChange", Changed; "onDidDelete", Deleted ];
  w
(* A file, created, changed or deleted (outside the workspace too) *)
let watch_file uri f =
  let path = Jv.to_string (Jv.get uri "path") in
  let base = String.sub path (String.rindex path '/' + 1) (String.length path - String.rindex path '/' - 1) in
  let w = call workspace "createFileSystemWatcher"
      [| Jv.new' (ns "RelativePattern") [| join uri ".."; str base |] |] in
  List.iter (fun (name, kind) -> ignore (listen w name (fun uri -> f kind uri)))
    [ "onDidCreate", Created; "onDidChange", Changed; "onDidDelete", Deleted ];
  w
let on_config f = listen workspace "onDidChangeConfiguration" (fun _ -> f ())
let dispose d = ignore (call d "dispose" [||])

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
(* (tests) what VS Code's providers give at a place *)
let execute name args = await (call (ns "commands") "executeCommand" (Array.of_list (str name :: args)))
let completion_labels uri p =
  Fut.map (function
      | Ok l when Jv.is_some l ->
        List.map (fun i -> let l = Jv.get i "label" in
                   Jv.to_string (if Jstr.equal (Jv.typeof l) (Jstr.v "string") then l else Jv.get l "label"))
          (Jv.to_list Fun.id (Jv.get l "items"))
      | _ -> [])
    (execute "vscode.executeCompletionItemProvider" [ uri; position_js p ])
let definition_targets uri p =
  Fut.map (function
      | Ok l when Jv.is_some l ->
        List.map (fun d ->
            let target = if Jv.is_some (Jv.get d "targetUri") then Jv.get d "targetUri" else Jv.get d "uri" in
            let r = if Jv.is_some (Jv.get d "targetRange") then Jv.get d "targetRange" else Jv.get d "range" in
            uri_key target, (range_of r).start)
          (Jv.to_list Fun.id l)
      | _ -> [])
    (execute "vscode.executeDefinitionProvider" [ uri; position_js p ])
let hover_texts uri p =
  Fut.map (function
      | Ok l when Jv.is_some l ->
        List.concat_map (fun h ->
            List.map (fun c -> Jv.to_string (if Jv.is_some (Jv.get c "value") then Jv.get c "value" else c))
              (Jv.to_list Fun.id (Jv.get h "contents")))
          (Jv.to_list Fun.id l)
      | _ -> [])
    (execute "vscode.executeHoverProvider" [ uri; position_js p ])

let error_message text = ignore (call window "showErrorMessage" [| str text |])
let open_external uri = ignore_promise (call (Jv.get vscode "env") "openExternal" [| call (ns "Uri") "parse" [| Jv.of_jstr uri |] |])

let quick_pick ~placeholder items =
  let objs = List.map (fun (label, description, detail) ->
      Jv.obj [| "label", str label; "description", str description; "detail", str detail |]) items in
  Fut.map (function
      | Ok r when Jv.is_some r ->
        let rec find i = function [] -> None | o :: rest -> if Jv.strict_equal o r then Some i else find (i + 1) rest in
        find 0 objs
      | _ -> None)
    (await (call window "showQuickPick" [| Jv.of_list Fun.id objs; Jv.obj [| "placeHolder", str placeholder; "matchOnDescription", Jv.true' |] |]))
let info_message text = ignore (call window "showInformationMessage" [| str text |])

(* Languages *)
type token = Jv.t
let cancelled t = Jv.is_some t && truthy (Jv.get t "isCancellationRequested")
type completion_kind = Function | Keyword | Class | Variable | Reference | Text | Module | Snippet
type completion = { label : Jstr.t; ckind : completion_kind; detail : Jstr.t; sort : Jstr.t; range : range option;
                    documentation : string option; resolve : (unit -> string option Fut.t) option }
let markdown ?(trusted = false) text =
  let m = Jv.new' (ns "MarkdownString") [| str text |] in
  if trusted then Jv.set m "isTrusted" Jv.true';
  m
let completion_js c =
  let kind = match c.ckind with
    | Function -> "Function" | Keyword -> "Keyword" | Class -> "Class" | Variable -> "Variable"
    | Reference -> "Reference" | Text -> "Text" | Module -> "Module" | Snippet -> "Snippet" in
  let item = Jv.new' (ns "CompletionItem") [| Jv.of_jstr c.label; Jv.get (ns "CompletionItemKind") kind |] in
  Jv.set item "detail" (Jv.of_jstr c.detail);
  Jv.set item "sortText" (Jv.of_jstr c.sort);
  Option.iter (fun r -> Jv.set item "range" (range_js r)) c.range;
  Option.iter (fun d -> Jv.set item "documentation" (markdown d)) c.documentation;
  (* (its documentation when VS Code shows it: resolveCompletionItem) *)
  Option.iter (fun r -> Jv.set item "texpressoResolve" (Jv.callback ~arity:1 (fun _ ->
      Fut.to_promise ~ok:Fun.id (Fut.map (fun d -> Ok (match d with Some d -> markdown d | None -> Jv.undefined)) (r ())))))
    c.resolve;
  item
let selector language = Jv.obj [| "language", str language |]
let promise f = Fut.to_promise ~ok:Fun.id (Fut.map Result.ok f)
let completions ~language ~triggers f =
  call (ns "languages") "registerCompletionItemProvider"
    (Array.append
       [| selector language;
          Jv.obj [| "provideCompletionItems", Jv.callback ~arity:4 (fun d p token _ ->
              promise (Fut.map (function
                  | None -> Jv.undefined
                  | Some (items, incomplete) ->
                    Jv.new' (ns "CompletionList") [| Jv.of_list completion_js items; Jv.of_bool incomplete |])
                  (f d (position_of p) token)));
                    "resolveCompletionItem", Jv.callback ~arity:2 (fun item _ ->
                        let r = Jv.get item "texpressoResolve" in
                        if not (Jv.is_some r) then item
                        else call (Jv.apply r [| Jv.undefined |]) "then" [| Jv.callback ~arity:1 (fun d ->
                            if Jv.is_some d then Jv.set item "documentation" d;
                            item) |]) |] |]
       (Array.of_list (List.map str triggers)))
type location = { target : uri; at : range }
let definitions ~language f =
  call (ns "languages") "registerDefinitionProvider"
    [| selector language;
       Jv.obj [| "provideDefinition", Jv.callback ~arity:3 (fun d p token ->
           promise (Fut.map (Jv.of_list (fun l -> Jv.new' (ns "Location") [| l.target; range_js l.at |]))
                      (f d (position_of p) token))) |] |]
let hovers ~language f =
  call (ns "languages") "registerHoverProvider"
    [| selector language;
       Jv.obj [| "provideHover", Jv.callback ~arity:3 (fun d p token ->
           promise (Fut.map (function
               | None -> Jv.undefined
               | Some (text, r) -> Jv.new' (ns "Hover") [| markdown ~trusted:true text; range_js r |])
               (f d (position_of p) token))) |] |]
let content_provider ~scheme f =
  call workspace "registerTextDocumentContentProvider"
    [| str scheme;
       Jv.obj [| "provideTextDocumentContent", Jv.callback ~arity:2 (fun uri _ ->
           promise (Fut.map (function Some t -> Jv.of_jstr t | None -> Jv.undefined) (f uri))) |] |]
let command_uri name arg =
  let json = Jv.to_string (call (Jv.get Jv.global "JSON") "stringify" [| Jv.of_list Json_value.to_json [ arg ] |]) in
  "command:" ^ name ^ "?" ^ Jv.to_string (call Jv.global "encodeURIComponent" [| str json |])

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

(* An output channel (View > Output) *)
type output = Jv.t
let output_channel name = call window "createOutputChannel" [| str name |]
let append_line o text = ignore (call o "appendLine" [| str text |])
let disposable_of_output o = o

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
let dispose_panel p = ignore (call p "dispose" [||])

(* The bundle *)
type bundle = { name : string; title : string; json : Jv.t; luatex : bool; origins : string list }
let bundle_of json =
  let origins =
    Jv.to_list Fun.id (call (Jv.get Jv.global "Object") "values" [| json |])
    |> List.filter_map (fun v ->
        if not (Jstr.equal (Jv.typeof v) (Jstr.v "string")) then None
        else match Jv.new' (Jv.get Jv.global "URL") [| v |] with
          | u -> Some (Jv.to_string (Jv.get u "origin"))
          | exception Jv.Error _ -> None)
    |> List.sort_uniq compare in
  { name = Jv.to_string (Jv.get json "name"); title = Jv.to_string (Jv.get json "title"); json;
    luatex = truthy (Jv.get json "luatexFormat"); origins }
let read_bundles uri =
  Fut.map (Result.map (fun bytes ->
      let text = call (Jv.new' (Jv.get Jv.global "TextDecoder") [||]) "decode" [| bytes |] in
      let json = call (Jv.get Jv.global "JSON") "parse" [| text |] in
      let all = Jv.to_list bundle_of (Jv.get json "bundles") in
      let default = Jv.to_string (Jv.get json "default") in
      (match List.find_opt (fun b -> b.name = default) all with Some b -> b | None -> List.hd all), all))
    (await (call (Jv.get workspace "fs") "readFile" [| uri |]))

(* The extension *)
let extension_uri c = Jv.get c "extensionUri"
let subscribe c d = ignore (call (Jv.get c "subscriptions") "push" [| d |])
let command_handler name f =
  call (ns "commands") "registerCommand" [| str name; Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined) |]
let execute_command name = ignore (call (ns "commands") "executeCommand" [| str name |])
let command_handler_json name f =
  call (ns "commands") "registerCommand"
    [| str name; Jv.callback ~arity:1 (fun arg -> f (Json_value.of_json arg); Jv.undefined) |]
let activate f =
  Jv.set (Jv.get (host_module ()) "exports") "activate" (Jv.callback ~arity:1 (fun c -> f c; Jv.undefined))

type timer = Jv.t
let set_timeout ms f = call Jv.global "setTimeout" [| Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined); Jv.of_int ms |]
let clear_timeout t = ignore (call Jv.global "clearTimeout" [| t |])
let now () = Jv.to_float (call (Jv.get Jv.global "Date") "now" [||])
