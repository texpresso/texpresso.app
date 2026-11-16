(* The messages between the view of the pages of the VS Code extension (its
   webview, vscode_view.ml) and the extension (vscode_extension.ml): typed
   here, as objects of JavaScript (postMessage) there. Places as the tags
   have them (page_editor.ml): lines from 1, columns in code points. *)

open Page_editor

type problem = {
  severity : string; (* error, warning, info *)
  file : Jstr.t option; line : int option;
  column : int option; (* in bytes, from 1 *)
  message : Jstr.t;
}

(* A section of the outline (outline.mli) *)
type section = { level : int; kind : string; file : Jstr.t; line : int; column : int; title : Jstr.t }

(* The editor shown, a file of the folder: its selection, the offset of its
   head in bytes (for the engine), the text selected *)
type editor = { selection : selection; offset : int; selected : Jstr.t; read_only : bool }

(* A file of the folder: the text of a document, or the contents of another *)
type file = Text of Jstr.t | Bytes of Brr.Tarray.uint8

type to_view =
  | Init of { main : Jstr.t; files : (Jstr.t * file) list; app : Jstr.t; bundle : Jv.t; engine : string }
  (* app: the address of media/app/ in the webview; bundle: that of the
     engine (as the BUNDLES of config.js, JSON); engine: xetex or luatex *)
  | Files of (Jstr.t * file) list (* the files changed *)
  | Editor of editor option (* None: no file of the folder shown *)
  | Count_cache (* (tests) how many files are kept: told as a status *)
  | Provided of { id : int; file : (Jstr.t * file) option } (* the answer to Need *)

type to_extension =
  | Loaded
  | Status of string
  | Log of { level : string; text : string } (* what the engine says as it runs: log, warn, error *)
  | Problems of problem list
  | Outline of section list
  | Mark of (int * string) option (* the page (from 0) and kind of the mark of the cursor *)
  | Go_to of Jstr.t * pos
  | Place_caret of Jstr.t * pos
  | Select of { file : Jstr.t; anchor : anchor; head : pos; by : by }
  | Open_file of Jstr.t
  | Replace_selection of Jstr.t * [ `Cut | `Paste ]
  | Edit of action
  | Focus
  | Open_uri of Jstr.t
  | Need of { id : int; paths : Jstr.t list }
  (* a file of the folder the engine looks up: the first of the paths
     there, if any (the folder is not listed: its files are read as they
     are needed) *)

(* ---------------------------------------------------------------- *)

let str = Jv.of_string and jstr = Jv.of_jstr and int = Jv.of_int
let get_str o k = Jv.to_string (Jv.get o k) and get_jstr o k = Jv.to_jstr (Jv.get o k)
let get_int o k = Jv.to_int (Jv.get o k)
let opt f o k = Jv.to_option f (Jv.get o k)
let obj = Jv.obj
let list f l = Jv.of_list f l
let to_list f o k = Jv.to_list f (Jv.get o k)

let pos_js (p : pos) = obj [| "line", int p.line; "column", int p.column |]
let pos_of o : pos = { line = get_int o "line"; column = get_int o "column" }
let by_name = function Char -> "char" | Word -> "word" | Line -> "line"
let by_of = function "word" -> Word | "line" -> Line | _ -> Char
let actions = [ Cut; Copy; Paste; Undo; Redo; Select_all ]
let action_of name = List.find_opt (fun a -> action_name a = name) actions

(* A field of the bundle (as the BUNDLES of config.js) *)
let bundle_field (b : Jv.t) k = Jv.to_string (Jv.get b k)
let file_js = function Text t -> Jv.of_jstr t | Bytes b -> Brr.Tarray.to_jv b
let file_of j = if Jv.instanceof j ~cons:(Jv.get Jv.global "Uint8Array") then Bytes (Brr.Tarray.of_jv j) else Text (Jv.to_jstr j)
let files_js l = Jv.obj (Array.of_list (List.map (fun (path, f) -> Jstr.to_string path, file_js f) l))
let files_of o =
  List.map (fun k -> Jv.to_jstr k, file_of (Jv.get o (Jv.to_string k)))
    (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Object") "keys" [| o |]))

let selection_js (s : selection) = obj [| "path", jstr s.path; "anchor", pos_js s.anchor; "head", pos_js s.head |]
let selection_of o : selection = { path = get_jstr o "path"; anchor = pos_of (Jv.get o "anchor"); head = pos_of (Jv.get o "head") }

let encode_to_view = function
  | Init i -> obj [| "type", str "init"; "main", jstr i.main; "files", files_js i.files; "app", jstr i.app;
                     "bundle", i.bundle; "engine", str i.engine |]
  | Files put -> obj [| "type", str "files"; "put", files_js put |]
  | Editor None -> obj [| "type", str "editor" |]
  | Editor (Some e) ->
    obj [| "type", str "editor"; "selection", selection_js e.selection; "offset", int e.offset;
           "selected", jstr e.selected; "readOnly", Jv.of_bool e.read_only |]
  | Count_cache -> obj [| "type", str "cache" |]
  | Provided { id; file = None } -> obj [| "type", str "provided"; "id", int id |]
  | Provided { id; file = Some (path, f) } ->
    obj [| "type", str "provided"; "id", int id; "path", jstr path; "file", file_js f |]

let decode_to_view m =
  match get_str m "type" with
  | "init" ->
    Some (Init { main = get_jstr m "main"; files = files_of (Jv.get m "files"); app = get_jstr m "app";
                 bundle = Jv.get m "bundle"; engine = get_str m "engine" })
  | "files" -> Some (Files (files_of (Jv.get m "put")))
  | "editor" ->
    Some (Editor (Option.map (fun s ->
        { selection = selection_of s; offset = get_int m "offset"; selected = get_jstr m "selected";
          read_only = Jv.to_bool (Jv.get m "readOnly") })
        (opt Fun.id m "selection")))
  | "cache" -> Some Count_cache
  | "provided" ->
    Some (Provided { id = get_int m "id";
                     file = Option.map (fun path -> path, file_of (Jv.get m "file")) (opt Jv.to_jstr m "path") })
  | _ -> None
  | exception Jv.Error _ -> None

let problem_js (p : problem) =
  obj [| "severity", str p.severity; "file", Jv.of_option ~none:Jv.null jstr p.file;
         "line", Jv.of_option ~none:Jv.null int p.line; "column", Jv.of_option ~none:Jv.null int p.column;
         "message", jstr p.message |]
let problem_of o : problem =
  { severity = get_str o "severity"; file = opt Jv.to_jstr o "file"; line = opt Jv.to_int o "line";
    column = opt Jv.to_int o "column"; message = get_jstr o "message" }
let section_js (s : section) =
  obj [| "level", int s.level; "kind", str s.kind; "file", jstr s.file; "line", int s.line;
         "column", int s.column; "title", jstr s.title |]
let section_of o : section =
  { level = get_int o "level"; kind = get_str o "kind"; file = get_jstr o "file"; line = get_int o "line";
    column = get_int o "column"; title = get_jstr o "title" }

let encode_to_extension = function
  | Loaded -> obj [| "type", str "loaded" |]
  | Status text -> obj [| "type", str "status"; "text", str text |]
  | Log { level; text } -> obj [| "type", str "log"; "level", str level; "text", str text |]
  | Problems l -> obj [| "type", str "problems"; "problems", list problem_js l |]
  | Outline l -> obj [| "type", str "outline"; "sections", list section_js l |]
  | Mark m -> obj [| "type", str "mark"; "page", (match m with Some (p, _) -> int p | None -> Jv.null);
                    "kind", (match m with Some (_, k) -> str k | None -> Jv.null) |]
  | Go_to (file, p) -> obj [| "type", str "goTo"; "file", jstr file; "pos", pos_js p |]
  | Place_caret (file, p) -> obj [| "type", str "placeCaret"; "file", jstr file; "pos", pos_js p |]
  | Select s ->
    obj [| "type", str "select"; "file", jstr s.file;
           "anchor", (match s.anchor with Editor -> Jv.null | Place p -> pos_js p);
           "head", pos_js s.head; "by", str (by_name s.by) |]
  | Open_file file -> obj [| "type", str "openFile"; "file", jstr file |]
  | Replace_selection (text, kind) ->
    obj [| "type", str "replaceSelection"; "text", jstr text; "kind", str (match kind with `Cut -> "cut" | `Paste -> "paste") |]
  | Edit a -> obj [| "type", str "edit"; "action", str (action_name a) |]
  | Focus -> obj [| "type", str "focus" |]
  | Open_uri uri -> obj [| "type", str "openUri"; "uri", jstr uri |]
  | Need { id; paths } -> obj [| "type", str "need"; "id", int id; "paths", list jstr paths |]

let decode_to_extension m =
  match get_str m "type" with
  | "loaded" -> Some Loaded
  | "status" -> Some (Status (get_str m "text"))
  | "log" -> Some (Log { level = get_str m "level"; text = get_str m "text" })
  | "problems" -> Some (Problems (to_list problem_of m "problems"))
  | "outline" -> Some (Outline (to_list section_of m "sections"))
  | "mark" -> Some (Mark (Option.map (fun p -> p, get_str m "kind") (opt Jv.to_int m "page")))
  | "goTo" -> Some (Go_to (get_jstr m "file", pos_of (Jv.get m "pos")))
  | "placeCaret" -> Some (Place_caret (get_jstr m "file", pos_of (Jv.get m "pos")))
  | "select" ->
    Some (Select { file = get_jstr m "file";
                   anchor = (match opt pos_of m "anchor" with Some p -> Place p | None -> Editor);
                   head = pos_of (Jv.get m "head"); by = by_of (get_str m "by") })
  | "openFile" -> Some (Open_file (get_jstr m "file"))
  | "need" -> Some (Need { id = get_int m "id"; paths = to_list Jv.to_jstr m "paths" })
  | "replaceSelection" ->
    Some (Replace_selection (get_jstr m "text", if get_str m "kind" = "cut" then `Cut else `Paste))
  | "edit" -> Option.map (fun a -> Edit a) (action_of (get_str m "action"))
  | "focus" -> Some Focus
  | "openUri" -> Some (Open_uri (get_jstr m "uri"))
  | _ -> None
  | exception Jv.Error _ -> None
