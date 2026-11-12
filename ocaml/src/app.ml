(* (A port of the variables of the script of index.html.) *)

open Brr

let v = Jstr.v
(* String(x), `${x}` *)
let str x = Jv.to_jstr (Jv.call Jv.global "String" [| x |])

(* $(id): document.getElementById (null when missing, as in JavaScript) *)
(* The document of the window of the preview, when detached (app_preview.ml):
   the elements of its pane are there *)
let preview_document = ref Jv.null
let el id =
  let e = Jv.call (Jv.get Jv.global "document") "getElementById" [| Jv.of_string id |] in
  El.of_jv (if Jv.is_null e && not (Jv.is_null !preview_document)
            then Jv.call !preview_document "getElementById" [| Jv.of_string id |] else e)

let decoder = lazy (Jv.new' (Jv.get Jv.global "TextDecoder") [||])
let decode bytes = Jv.to_jstr (Jv.call (Lazy.force decoder) "decode" [| bytes |])

(* The project open (project.ml), its files *)
let the_project : Project.t option ref = ref None
let project () = Option.get !the_project
let has_file path = Project.has (project ()) path
let file path = Project.file (project ()) path
(* The main file of the project, if any *)
let main () = Project.main (project ())
let is_main path = match main () with Some m -> Js.Str.equal m path | None -> false

(* The engine of the project, and those its bundle allows *)
(* The bundle of the project (BUNDLES of config.js: { name, title, ... }),
   its engine and those the bundle allows (set by app_start.ml) *)
let the_bundle : Engine_messages.bundle option ref = ref None
let bundle () = Option.get !the_bundle
let the_engine = ref Jstr.empty
let engine () = !the_engine
let the_engines : Jstr.t list ref = ref []
let engines () = !the_engines
(* ENGINES of config.js: name → title *)
let engine_title name = match Config.engine_title name with Some t -> t | None -> v "undefined"
let engine_names () = List.map fst (Config.engines ())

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

(* The compilation (app_compile.ml): the worker, whether the engine works
   on the latest change, whether a change waits to be sent (dirty, and its
   timer: debounce), whether the run must start again (main file
   changed...), the message of a run that failed (shown as a problem when
   TeX left no error, see app_problems.ml), the time of the last edit, the
   page waited for to be drawn, the version of the texts that bytes of the
   output are made of (a WeakMap) *)
let worker = ref Jv.null
let busy = ref false
let dirty = ref false
let debounce = ref Jv.null
let need_restart = ref false
let fatal_message = ref Jv.null
let last_edit = ref Float.neg_infinity
let waiting_draw = ref (-1)
let text_version_of = Jv.new' (Jv.get Jv.global "WeakMap") [||]
(* The paths put and removed since the files were last sent to the worker
   (Sets) *)
let pending_put = Jv.new' (Jv.get Jv.global "Set") [||]
let pending_remove = Jv.new' (Jv.get Jv.global "Set") [||]
(* Changes sent, the engine not rolled back for them yet (app_tags.ml) *)
let changes_untaken = ref false
(* The preview is in a window of its own (app_preview.ml); bring that
   window to the front *)
let preview_detached = ref false
let focus_preview_window = ref (fun () -> ())
(* The preview put in its window (true) or back (false) *)
let detach_preview = ref (fun (_ : bool) -> ())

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
     let saved = match Jv.call (Local_storage.storage ()) "getItem" [| Jv.of_string settings_key |] with
       | s when Jv.is_null s -> Jv.null
       | s -> Jv.call Dom.json "parse" [| s |] in
     ignore (Jv.call (Jv.get Jv.global "Object") "assign" [| s; if Jv.is_none saved then Jv.obj [||] else saved |])
   with Jv.Error _ -> ());
  s)
let settings () = Lazy.force the_settings
let save_settings () =
  try ignore (Jv.call (Local_storage.storage ()) "setItem"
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
let is_open path = match !the_open_path with Some p -> Js.Str.equal p path | None -> false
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
(* The functions of the sections that those before them call: set by
   their sections as they load *)
type hooks = {
  (* app_editor_view.ml: the state of a text file, made if need be *)
  mutable state_of : Jstr.t -> Jv.t;
  (* app_views.ml: a file in the editor (none: no file), at a line and a
     column (in bytes from 1, as the engine has it) *)
  mutable open_file : Jstr.t option -> int option -> int option -> unit;
  (* app_editor.ml: the editor's texts into the project; the edits sent to
     the worker; the cursor sent; a text sent whole at a version; patches
     sent (whether any) *)
  mutable save_edits : unit -> unit;
  mutable flush_edits : unit -> unit;
  mutable send_cursor : unit -> unit;
  mutable sent_whole : Jstr.t -> int -> unit;
  mutable send_patches : unit -> bool;
  (* app_compile.ml *)
  mutable compile : unit -> unit;
  mutable output_complete : unit -> bool;
  mutable send_view : unit -> unit;
  mutable drawn_page : unit -> unit;
  (* app_files.ml: the files pane *)
  mutable render_files : unit -> unit;
  (* app_definitions.ml: a question to the engine (see QUERY in
     complete.ml), its fields or null; a file of the bundle shown; whether
     the document loads a package at a line of a file *)
  mutable ask_engine : Jv.t -> Jv.t Fut.t;
  mutable show_bundle_file : name:Jstr.t -> path:Jstr.t -> line:int -> column:int -> unit;
  mutable package_loaded : Jstr.t -> int -> Jstr.t -> bool Fut.t;
  (* app_tags.ml: the line of the cursor shown in the preview (whether it
     could be) *)
  mutable show_in_preview : unit -> bool;
  (* app_settings.ml: the project compiled with another engine (asked
     first) *)
  mutable change_engine : Jstr.t -> unit;
  (* app_spelling.ml: the mode of the spelling, the dictionaries there
     are (a promise), the spelling set again *)
  mutable spell_mode : unit -> string;
  mutable dictionary_list : unit -> Jv.t;
  mutable set_spell : unit -> unit;
}
let unset _ = failwith "App.hooks: not set"
let hooks = {
  state_of = unset; open_file = (fun _ _ _ -> unset ()); save_edits = unset; flush_edits = unset;
  send_cursor = unset; sent_whole = (fun _ _ -> unset ()); send_patches = unset; compile = unset;
  output_complete = unset; send_view = unset; drawn_page = unset; render_files = unset; ask_engine = unset;
  show_bundle_file = (fun ~name:_ ~path:_ ~line:_ ~column:_ -> unset ()); package_loaded = (fun _ _ _ -> unset ());
  show_in_preview = unset; change_engine = unset; spell_mode = unset; dictionary_list = unset; set_spell = unset;
}
let state_of path = hooks.state_of path
let open_file ?line ?column path = hooks.open_file (Some path) line column
let save_edits () = hooks.save_edits ()
let flush_edits () = hooks.flush_edits ()
let send_cursor () = hooks.send_cursor ()
let compile () = hooks.compile ()
let render_files () = hooks.render_files ()
let ask_engine question = Fut.map Result.ok (hooks.ask_engine question)
let show_bundle_file ~name ~path ~line ~column = hooks.show_bundle_file ~name ~path ~line ~column
let package_loaded name line path = hooks.package_loaded name line path
let change_engine name = hooks.change_engine name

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

(* The Shared of the project while it is shared and this tab edits it
   (collab.ml) *)
let the_shared : Collab.shared option ref = ref None
let shared () = !the_shared
(* Shared or not: the chat follows (app_chat.ml) *)
let shared_changed = ref (fun () -> ())
let set_shared x = the_shared := x; !shared_changed ()
(* The place of the editor sent to the chat (app_chat.ml), while shared *)
let chat_place : (unit -> unit) option ref = ref None

(* The page opens again (another project, bundle or engine): nothing more
   is saved from it *)
let leaving = ref false


(* The parameters of the address after #, as URLSearchParams *)
let hash_params () =
  let hash = Jv.to_jstr (Jv.get (Jv.get Jv.global "location") "hash") in
  Jv.new' (Jv.get Jv.global "URLSearchParams") [| Jv.of_jstr (Jstr.slice ~start:1 hash) |]

(* The key of the conversation of AI assistance about a project, kept in
   this browser *)
let ai_conversation_key id = Jstr.append (v "texpresso.ai.conversation.") id

(* BUNDLES of config.js: name → { title, ... } *)
let bundle_title name = match Config.bundle name with Some b -> Jstr.v b.title | None -> name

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


let performance_now () = Jv.to_float (Jv.call (Jv.get Jv.global "performance") "now" [||])

(* The viewer of the document, the pages in the preview, the overlay of the
   edits (set up by app_preview.ml) *)
let the_viewer : Render.viewer option ref = ref None
let viewer () = Option.get !the_viewer
let the_preview : Preview.t option ref = ref None
let preview () = Option.get !the_preview
let the_overlay : Overlay.t option ref = ref None

(* The zoom of the preview kept in the meta of the project, as a mode *)
let zoom_mode : Project.zoom -> Preview.mode = function
  | Zoom_name s -> Preview.mode_of_string s
  | Zoom_scale x -> Scale x
let mode_zoom : Preview.mode -> Project.zoom = function
  | Fit_width -> Zoom_name (v "fit-width")
  | Fit_page -> Zoom_name (v "fit-page")
  | Scale x -> Zoom_scale x
let same_zoom (a : Project.zoom) (b : Project.zoom) = match a, b with
  | Zoom_name a, Zoom_name b -> Js.Str.equal a b
  | Zoom_scale a, Zoom_scale b -> Float.equal a b && not (Float.is_nan a)
  | _ -> false

(* The edits sent to the engine, by version (edits.ml): the places of the
   clock read before them move with them *)
let sent_edits = Edits.create ()
