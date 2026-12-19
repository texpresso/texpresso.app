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

(* A change of the text of a document, as VS Code has it: the range
   replaced, in the text before the changes of its edit (lines from 0,
   columns in UTF-16 units), the text put there *)
type change = { start_line : int; start_unit : int; stop_line : int; stop_unit : int; text : Jstr.t }

(* A frame of the stack of a glyph (Tags.stack): its kind (text, the glyph
   itself; macro, a call it was made in; input, a place reading the file of
   the calls), its file (of the folder, as the engine has it, or of the
   distribution: dist), line from 1, column in code points from 0; file
   None: not known *)
type frame = { kind : string; file : Jstr.t option; dist : bool; line : int; column : int }

(* The frames, innermost first, and the one a click on the glyph goes to *)
type stack = { frames : frame list; target : int option }

(* A question of the extension to the view *)
type question =
  | Query of { kind : int; path : Jstr.t; line : int; column : int; arg : Jstr.t; flag : int }
  (* to the engine (tex_query in driver/src/rmain.c, worker.ml): kind 0
     complete, 1 prefix, 2 environments, 3 definition *)
  | Caret_stack (* the stack of the glyph of the caret of the editor *)
  | Bundle_file of Jstr.t (* a file of the distribution *)
  | Packages (* the names of the packages and classes of the distribution *)

type answer =
  | Fields of Jstr.t list option (* None: no engine *)
  | Stack of (stack, string) result (* Error: why none *)
  | Data of Brr.Tarray.uint8 option
  | Names of Jstr.t list

(* When the passes at the end of the document run by themselves (the
   setting texpresso.passes): once, then when the bibliography changes, or
   whenever typing pauses too *)
type passes = Once | Bibliography | Idle

type to_view =
  | Init of { main : Jstr.t; files : (Jstr.t * file) list; app : Jstr.t; bundle : Jv.t; engine : string }
  (* app: the address of media/app/ in the webview; bundle: that of the
     engine (as the BUNDLES of config.js, JSON); engine: xetex or luatex *)
  | Files of (Jstr.t * file) list (* the files changed *)
  | Patch of { path : Jstr.t; changes : change list }
  (* an edit of a text sent before: its changes, not overlapping, in no
     given order *)
  | Editor of editor option (* None: no file of the folder shown *)
  | Count_cache (* (tests) how many files are kept: told as a status *)
  | Provided of { id : int; file : (Jstr.t * file) option } (* the answer to Need *)
  | Ask of { id : int; question : question } (* answered by Reply *)
  | Passes of passes
  | Run_passes (* the passes now *)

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
  | Need of { id : int; paths : Jstr.t list; in_bundle : bool }
  (* a file of the folder the engine looks up: the first of the paths
     there, if any (the folder is not listed: its files are read as they
     are needed); in_bundle: the distribution has one of them (it comes
     before the directories of TEXINPUTS after its default entry) *)
  | Reply of { id : int; answer : answer }
  | Stack_clicked of (stack, string) result (* Ctrl-click on the pages *)
  | Passes_running of bool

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

let frame_js (f : frame) =
  obj [| "kind", str f.kind; "file", Jv.of_option ~none:Jv.null jstr f.file; "dist", Jv.of_bool f.dist;
         "line", int f.line; "column", int f.column |]
let frame_of o : frame =
  { kind = get_str o "kind"; file = opt Jv.to_jstr o "file"; dist = Jv.to_bool (Jv.get o "dist");
    line = get_int o "line"; column = get_int o "column" }
let stack_js = function
  | Ok s -> obj [| "frames", list frame_js s.frames; "target", Jv.of_option ~none:Jv.null int s.target |]
  | Error reason -> obj [| "reason", str reason |]
let stack_of o =
  match opt Jv.to_string o "reason" with
  | Some r -> Error r
  | None -> Ok { frames = to_list frame_of o "frames"; target = opt Jv.to_int o "target" }
let question_js = function
  | Query q -> obj [| "q", str "query"; "kind", int q.kind; "path", jstr q.path; "line", int q.line;
                      "column", int q.column; "arg", jstr q.arg; "flag", int q.flag |]
  | Caret_stack -> obj [| "q", str "caretStack" |]
  | Bundle_file name -> obj [| "q", str "bundleFile"; "name", jstr name |]
  | Packages -> obj [| "q", str "packages" |]
let question_of o =
  match get_str o "q" with
  | "query" -> Some (Query { kind = get_int o "kind"; path = get_jstr o "path"; line = get_int o "line";
                             column = get_int o "column"; arg = get_jstr o "arg"; flag = get_int o "flag" })
  | "caretStack" -> Some Caret_stack
  | "bundleFile" -> Some (Bundle_file (get_jstr o "name"))
  | "packages" -> Some Packages
  | _ -> None
let answer_js = function
  | Fields f -> obj [| "a", str "fields"; "fields", Jv.of_option ~none:Jv.null (list jstr) f |]
  | Stack s -> obj [| "a", str "stack"; "stack", stack_js s |]
  | Data d -> obj [| "a", str "data"; "data", Jv.of_option ~none:Jv.null Brr.Tarray.to_jv d |]
  | Names l -> obj [| "a", str "names"; "names", list jstr l |]
let answer_of o =
  match get_str o "a" with
  | "fields" -> Fields (opt (Jv.to_list Jv.to_jstr) o "fields")
  | "stack" -> Stack (stack_of (Jv.get o "stack"))
  | "data" -> Data (opt Brr.Tarray.of_jv o "data")
  | _ -> Names (to_list Jv.to_jstr o "names")
let passes_name = function Once -> "once" | Bibliography -> "bibliography" | Idle -> "idle"
let passes_of = function "once" -> Once | "idle" -> Idle | _ -> Bibliography

let selection_js (s : selection) = obj [| "path", jstr s.path; "anchor", pos_js s.anchor; "head", pos_js s.head |]
let selection_of o : selection = { path = get_jstr o "path"; anchor = pos_of (Jv.get o "anchor"); head = pos_of (Jv.get o "head") }

let encode_to_view = function
  | Init i -> obj [| "type", str "init"; "main", jstr i.main; "files", files_js i.files; "app", jstr i.app;
                     "bundle", i.bundle; "engine", str i.engine |]
  | Files put -> obj [| "type", str "files"; "put", files_js put |]
  | Patch { path; changes } ->
    obj [| "type", str "patch"; "path", jstr path;
           "changes", list (fun c -> Jv.of_array Fun.id [| int c.start_line; int c.start_unit; int c.stop_line;
                                                            int c.stop_unit; jstr c.text |]) changes |]
  | Editor None -> obj [| "type", str "editor" |]
  | Editor (Some e) ->
    obj [| "type", str "editor"; "selection", selection_js e.selection; "offset", int e.offset;
           "selected", jstr e.selected; "readOnly", Jv.of_bool e.read_only |]
  | Count_cache -> obj [| "type", str "cache" |]
  | Provided { id; file = None } -> obj [| "type", str "provided"; "id", int id |]
  | Provided { id; file = Some (path, f) } ->
    obj [| "type", str "provided"; "id", int id; "path", jstr path; "file", file_js f |]
  | Ask { id; question } -> obj [| "type", str "ask"; "id", int id; "question", question_js question |]
  | Passes p -> obj [| "type", str "passes"; "mode", str (passes_name p) |]
  | Run_passes -> obj [| "type", str "runPasses" |]

let decode_to_view m =
  match get_str m "type" with
  | "init" ->
    Some (Init { main = get_jstr m "main"; files = files_of (Jv.get m "files"); app = get_jstr m "app";
                 bundle = Jv.get m "bundle"; engine = get_str m "engine" })
  | "files" -> Some (Files (files_of (Jv.get m "put")))
  | "patch" ->
    let n c i = Jv.to_int (Jv.Jarray.get c i) in
    Some (Patch { path = get_jstr m "path";
                  changes = to_list (fun c -> { start_line = n c 0; start_unit = n c 1; stop_line = n c 2;
                                                stop_unit = n c 3; text = Jv.to_jstr (Jv.Jarray.get c 4) })
                      m "changes" })
  | "editor" ->
    Some (Editor (Option.map (fun s ->
        { selection = selection_of s; offset = get_int m "offset"; selected = get_jstr m "selected";
          read_only = Jv.to_bool (Jv.get m "readOnly") })
        (opt Fun.id m "selection")))
  | "cache" -> Some Count_cache
  | "provided" ->
    Some (Provided { id = get_int m "id";
                     file = Option.map (fun path -> path, file_of (Jv.get m "file")) (opt Jv.to_jstr m "path") })
  | "ask" -> Option.map (fun question -> Ask { id = get_int m "id"; question }) (question_of (Jv.get m "question"))
  | "passes" -> Some (Passes (passes_of (get_str m "mode")))
  | "runPasses" -> Some Run_passes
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
  | Need { id; paths; in_bundle } ->
    obj [| "type", str "need"; "id", int id; "paths", list jstr paths; "inBundle", Jv.of_bool in_bundle |]
  | Reply { id; answer } -> obj [| "type", str "reply"; "id", int id; "answer", answer_js answer |]
  | Stack_clicked s -> obj [| "type", str "stackClicked"; "stack", stack_js s |]
  | Passes_running on -> obj [| "type", str "passesRunning"; "on", Jv.of_bool on |]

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
  | "need" -> Some (Need { id = get_int m "id"; paths = to_list Jv.to_jstr m "paths";
                           in_bundle = Jv.to_bool (Jv.get m "inBundle") })
  | "reply" -> Some (Reply { id = get_int m "id"; answer = answer_of (Jv.get m "answer") })
  | "stackClicked" -> Some (Stack_clicked (stack_of (Jv.get m "stack")))
  | "passesRunning" -> Some (Passes_running (Jv.to_bool (Jv.get m "on")))
  | "replaceSelection" ->
    Some (Replace_selection (get_jstr m "text", if get_str m "kind" = "cut" then `Cut else `Paste))
  | "edit" -> Option.map (fun a -> Edit a) (action_of (get_str m "action"))
  | "focus" -> Some Focus
  | "openUri" -> Some (Open_uri (get_jstr m "uri"))
  | _ -> None
  | exception Jv.Error _ -> None
