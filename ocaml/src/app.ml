(* The page of the app: the script of index.html, moving to OCaml one
   section at a time (app_*.ml, in the order of the script; see the
   README). A section moved has its setup called where it was, and the
   script keeps a function of one line for each of its functions that the
   rest calls, so that nothing else changes.

   What a section moved uses of the parts still in the script, it reads
   here, through [js]: an object of the script with getters for its
   variables and its functions. These go from here to OCaml as the parts
   that own them move.

   (A port of the script of index.html.) *)

open Brr

let js = ref Jv.undefined
let get k = Jv.get !js k
let call k args = Jv.apply (get k) args

let v = Jstr.v
(* String(x), `${x}` *)
let str x = Jv.to_jstr (Jv.call Jv.global "String" [| x |])

(* $(id): document.getElementById (null when missing, as in JavaScript) *)
let el id = El.of_jv (Jv.call (Jv.get Jv.global "document") "getElementById" [| Jv.of_string id |])

let decoder = lazy (Jv.new' (Jv.get Jv.global "TextDecoder") [||])
let decode bytes = Jv.to_jstr (Jv.call (Lazy.force decoder) "decode" [| bytes |])

(* The project open (project.ml), its files *)
let the_project : Project.t option ref = ref None
let project () = Option.get !the_project
let has_file path = Project.has (project ()) path
let file path = Project.file (project ()) path
(* The main file of the project, if any *)
let main () = Project.main (project ())
let is_main path = match main () with Some m -> Jstr.equal m path | None -> false

(* The engine of the project, and those its bundle allows *)
(* The bundle of the project (BUNDLES of config.js: { name, title, ... }),
   its engine and those the bundle allows (set by app_start.ml) *)
let the_bundle = ref Jv.undefined
let bundle () = !the_bundle
let the_engine = ref Jstr.empty
let engine () = !the_engine
let the_engines : Jstr.t list ref = ref []
let engines () = !the_engines
(* ENGINES of config.js: name → title *)
let engine_title name = str (Jv.call (Config.get "ENGINES") "get" [| Jv.of_jstr name |])
let engine_names () = Jv.to_list Jv.to_jstr (Jv.call (Jv.get Jv.global "Array") "from"
                                                [| Jv.call (Config.get "ENGINES") "keys" [||] |])

(* The TeX log of the run shown (bytes) *)
(* The outputs of the engine for the current run (enum output_channel in
   engine/src/rmain.c: 2, SyncTeX in the former driver, is not read: the
   tags replace it) *)
let newline = 10 and record_end = 0 (* records of the diagnostics, see diagnostics.ml *)
let dvi = Output.create ()
let log = Output.create ~separator:newline ()
let terminal = Output.create ~separator:newline ()
let diag = Output.create ~separator:record_end ()
let clock_out = Output.create () and files_out = Output.create () and calls_out = Output.create ()
let channels = [ 0, dvi; 1, log; 3, terminal; 4, diag; 5, clock_out; 6, files_out; 7, calls_out ]
let log_shown () = Tarray.to_jv (Output.shown log)

(* The problems of the run shown, with their index in the order of the
   diagnostics then the log (app_problems.ml) *)
let problems : (int * Diagnostics.problem) list ref = ref []

(* The message of a run that failed, shown as a problem when TeX left no
   error *)
let fatal_message () = let m = get "fatalMessage" in if Js.truthy m then Some (Jv.to_jstr m) else None

(* The outputs of the engine (diagnostics, log): their bytes shown *)
let diag_shown () = Tarray.to_jv (Output.shown diag)

let set_timeout f ms = Jv.call Jv.global "setTimeout" [| Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined); Jv.of_int ms |]
let clear_timeout t = ignore (Jv.call Jv.global "clearTimeout" [| t |])

(* The state of the document, as a mark that changes only when the state
   lasts, not at every keystroke: compiling shows after a second, errors
   after a moment (the time to finish typing a command), success at once.
   The details are its tooltip. *)
let mark = function "busy" -> "⋯" | "ok" -> "✓" | _ -> "✕"
let mark_delay = function "busy" -> 1000 | "error" -> 1500 | _ -> 0
let mark_state = ref "busy"
let mark_timer = ref Jv.null
let set_status state text =
  let status = el "status" in
  Dom.set_prop status "title" (Jv.of_jstr text);
  El.set_at (v "aria-label") (Some text) status;
  clear_timeout !mark_timer;
  if state <> !mark_state then begin
    let show () =
      mark_state := state;
      Dom.set_text status (v (mark state));
      Dom.set_prop status "className" (Jv.of_string state) in
    if mark_delay state <> 0 then mark_timer := set_timeout show (mark_delay state)
    else show ()
  end

(* Messages about what the user did: shown for a while, then faded out *)
let notice_timer = ref Jv.null
let notify ?(is_error = false) text =
  let notice = el "notice" in
  Dom.set_text notice text;
  El.set_class (v "error") is_error notice;
  El.set_class (v "shown") true notice;
  clear_timeout !notice_timer;
  notice_timer := set_timeout (fun () -> El.set_class (v "shown") false notice) (if is_error then 8000 else 4000)

(* Settings of this browser (the ⚙ dialog): the place of the cursor in the
   preview (null until set: shown with the tags, see showCursor), the
   preview on the left, Vim keys, the theme (auto follows the system),
   crash reports, the topics open in the dialog, AI assistance (off
   until enabled; its provider, and the model chosen for each provider:
   see ai.ml, which keeps the keys) *)
let settings_key = "texpresso.settings"
let the_settings = lazy (
  let s = Jv.obj [|
      "cursor", Jv.null; "swap", Jv.false'; "vim", Jv.false'; "theme", Jv.of_string "auto"; "darkPages", Jv.true';
      "crashes", Jv.true'; "lowPower", Jv.false'; "open", Jv.of_list Jv.of_string [ "editor" ];
      "ai", Jv.obj [| "enabled", Jv.false'; "provider", Jv.of_string (List.hd Ai.providers).id; "models", Jv.obj [||] |] |] in
  (try
     let saved = match Jv.call (Dom.storage ()) "getItem" [| Jv.of_string settings_key |] with
       | s when Jv.is_null s -> Jv.null
       | s -> Jv.call Dom.json "parse" [| s |] in
     ignore (Jv.call (Jv.get Jv.global "Object") "assign" [| s; if Jv.is_none saved then Jv.obj [||] else saved |])
   with Jv.Error _ -> ());
  s)
let settings () = Lazy.force the_settings
let save_settings () =
  try ignore (Jv.call (Dom.storage ()) "setItem"
                [| Jv.of_string settings_key; Jv.call Dom.json "stringify" [| Lazy.force the_settings |] |])
  with Jv.Error _ -> ()
let system_dark = lazy (Jv.call Jv.global "matchMedia" [| Jv.of_string "(prefers-color-scheme: dark)" |])
let is_dark () =
  let theme = Jv.get (Lazy.force the_settings) "theme" in
  Jv.strict_equal theme (Jv.of_string "dark")
  || (Jv.strict_equal theme (Jv.of_string "auto") && Js.truthy (Jv.get (Lazy.force system_dark) "matches"))

(* A first visit: no project yet, not by a link (see the welcome in
   app_start.ml) *)
let first_visit = ref false

(* The editor (app_editor_view.ml): the CodeMirror EditorView, the file
   open in it *)
let the_editor : Jv.t option ref = ref None
let editor () = Option.get !the_editor
let the_open_path : Jstr.t option ref = ref None
let open_path () = !the_open_path
let is_open path = match !the_open_path with Some p -> Jstr.equal p path | None -> false
(* path → EditorState of the text files (a Map) *)
let states = Jv.new' (Jv.get Jv.global "Map") [||]
(* path → the Y.Text of the state of a file of a shared project (a Map) *)
let state_texts = Jv.new' (Jv.get Jv.global "Map") [||]
(* The paths edited, not yet saved in the project (a Set) *)
let edited = Jv.new' (Jv.get Jv.global "Set") [||]
(* The texts of the edited files that the worker has, so that changes can
   be sent as patches: path → { doc, ascii, changes } (see app_editor.ml) *)
let sent_texts = Jv.new' (Jv.get Jv.global "Map") [||]
(* The version of the texts sent to the worker (the output says which it
   is made of) *)
let text_version = ref 0
(* The parts of the editor's configuration that change: the theme, the
   keys, the spelling *)
let compartment = lazy (fun () -> Jv.new' (Cm.get "Compartment") [||])
let editor_theme = lazy (Lazy.force compartment ())
let editor_keys = lazy (Lazy.force compartment ())
let editor_spell = lazy (Lazy.force compartment ())
(* The state of a file: the editor's for the file open *)
let editor_state path =
  if is_open path then Jv.get (editor ()) "state" else Jv.call states "get" [| Jv.of_jstr path |]
(* The state of a text file, made if need be (app_editor_view.ml) *)
let state_of_ref : (Jstr.t -> Jv.t) ref = ref (fun _ -> Jv.undefined)
let state_of path = !state_of_ref path

let reveal pane = ignore (call "reveal" [| Jv.of_string pane |])
let open_file ?line ?column path =
  ignore (call "openFile" [| Jv.of_jstr path; Js.nullable Jv.of_int line; Js.nullable Jv.of_int column |])

(* The panel in a corner and AI assistance in it (app_assistance.ml), once
   set up *)
let the_panel : Feedback.panel option ref = ref None
let the_assist : Assist.t option ref = ref None
let open_panel tab = Option.iter (fun (p : Feedback.panel) -> p.open_ (Some tab)) !the_panel
(* A question in the AI tab (the quick actions) *)
let ask_ai text =
  open_panel "ai";
  Option.iter (fun (a : Assist.t) -> ignore (a.ask text)) !the_assist

(* A crash of the page, the engine or the worker, reported unless turned
   off (crashes.ml, set up in app_start.ml): kind, message, stack *)
let report_crash : (string -> Jstr.t -> Jstr.t -> unit) ref = ref (fun _ _ _ -> ())
(* A question to the engine (see QUERY in complete.ml): its answer, the
   fields, or null *)
let ask_engine question = Sync.await_js (call "askEngine" [| question |])
let show_bundle_file def = ignore (call "showBundleFile" [| def |])
(* The bytes of a file as TeX sees it (the editor's text for the open one) *)
let package_loaded name line path =
  Sync.await_js (call "packageLoaded" [| Jv.of_jstr name; Jv.of_int line; Jv.of_jstr path |])

let change_engine name = ignore (call "changeEngine" [| Jv.of_jstr name |])

(* The Shared of the project while it is shared and this tab edits it
   (collab.ml) *)
let the_shared : Collab.shared option ref = ref None
let shared () = !the_shared
let set_shared x = the_shared := x

(* The page opens again (another project, bundle or engine): nothing more
   is saved from it *)
let leaving = ref false

(* The editor's texts into the project *)
let save_edits () = ignore (call "saveEdits" [||])

(* The parameters of the address after #, as URLSearchParams *)
let hash_params () =
  let hash = Jv.to_jstr (Jv.get (Jv.get Jv.global "location") "hash") in
  Jv.new' (Jv.get Jv.global "URLSearchParams") [| Jv.of_jstr (Jstr.slice ~start:1 hash) |]

(* The key of the conversation of AI assistance about a project, kept in
   this browser *)
let ai_conversation_key id = Jstr.append (v "texpresso.ai.conversation.") id

(* BUNDLES of config.js: name → { title, ... } *)
let bundle_title name =
  let b = Jv.call (Config.get "BUNDLES") "get" [| Jv.of_jstr name |] in
  let t = if Jv.is_none b then Jv.undefined else Jv.get b "title" in
  if Jv.is_none t then name else str t

let session_set key value =
  try ignore (Jv.call (Jv.get Jv.global "sessionStorage") "setItem" [| Jv.of_string key; Jv.of_jstr value |])
  with Jv.Error _ -> ()
let reload () = ignore (Jv.call (Jv.get Jv.global "location") "reload" [||])

(* The sync of the project with a folder on disk or of Dropbox (sync.ml),
   if any *)
let folder_sync : Sync.t option ref = ref None

(* Files written by TeX: those of the current run (a Map: path → bytes),
   and those kept for the next visit ({ keep, files, over }, JSON) *)
let written = Jv.new' (Jv.get Jv.global "Map") [||]
let outputs () = written
let the_kept = ref Jv.null
let kept () = !the_kept

(* The run must start again (main file changed...) *)
let set_need_restart b = Jv.set !js "needRestart" (Jv.of_bool b)
let compile () = ignore (call "compile" [||])
let render_files () = ignore (call "renderFiles" [||])

(* The editing state, of the editor and compilation sections *)
let last_edit () = Jv.to_float (get "lastEdit")
let busy () = Js.truthy (get "busy")
(* The tags of the run (tags.ml), or null *)
let performance_now () = Jv.to_float (Jv.call (Jv.get Jv.global "performance") "now" [||])

(* The settings of this browser (the ⚙ dialog), JSON *)


(* The viewer of the document, the pages in the preview, the overlay of the
   edits (set up by app_preview.ml) *)
let the_viewer : Render.viewer option ref = ref None
let viewer () = Option.get !the_viewer
let the_preview : Preview.t option ref = ref None
let preview () = Option.get !the_preview
let the_overlay : Overlay.t option ref = ref None

(* The edits sent to the engine, by version (edits.ml): the places of the
   clock read before them move with them *)
let sent_edits = Edits.create ()
