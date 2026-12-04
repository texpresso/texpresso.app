(* (A port of the variables of the script of index.html.) *)

open Brr

let v = Jstr.v

(* $(id): document.getElementById (null when missing, as in JavaScript) *)
(* The document of the window of the preview, when detached (app_preview.ml):
   the elements of its pane are there *)
let preview_document : Document.t option ref = ref None
let el id = Dom_more.element_by_id ?also:!preview_document id

let decode = Js.decode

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
(* The input clock (CHAN_CLOCK, CHAN_FILES, CHAN_CALLS: the tags) *)
let clock_log = Clock_log.create ()
(* How far the engine read (CHAN_PROGRESS in rmain.c): the clock, None
   after a backtrack until it says *)
let progress_out = Output.create ()
let progress () =
  let d = Output.data progress_out in
  if Brr.Tarray.length d < 4 then None
  else Some (Js.byte d 0 lor (Js.byte d 1 lsl 8) lor (Js.byte d 2 lsl 16) lor (Js.byte d 3 lsl 24))
let channels = [ 0, dvi; 1, log; 3, terminal; 4, diag; 8, progress_out ]
let clock_channels = [ 5, Clock_log.write_clock; 6, Clock_log.write_files; 7, Clock_log.write_calls ]
let log_shown () = Output.shown log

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
let worker : Brr_webworkers.Worker.t option ref = ref None
let busy = ref false
let dirty = ref false
let debounce = Timer.create ()
let need_restart = ref false
let fatal_message : Jstr.t option ref = ref None
let last_edit = ref Float.neg_infinity
let waiting_draw = ref (-1)
let text_version_of : (Xdv.doc, int) Weak_map.t = Weak_map.create ()
(* The paths put and removed since the files were last sent to the worker
   (Sets) *)
let pending_put = Js_set.create ()
let pending_remove = Js_set.create ()
(* Changes sent, the engine not rolled back for them yet (app_tags.ml);
   the files they are in *)
let changes_untaken = ref false
let untaken_paths = Js_set.create ()
(* The preview is in a window of its own (app_preview.ml); bring that
   window to the front *)
let preview_detached = ref false
let focus_preview_window = ref (fun () -> ())
(* The preview put in its window (true) or back (false) *)
let detach_preview = ref (fun (_ : bool) -> ())

(* The outputs of the engine (diagnostics, log): their bytes shown *)
let diag_shown () = Output.shown diag

(* The state of the document, as a mark that changes only when the state
   lasts, not at every keystroke: compiling shows after a second, errors
   after a moment (the time to finish typing a command), success at once.
   The details are its tooltip. *)
let mark = function "busy" -> "⋯" | "ok" -> "✓" | _ -> "✕"
let mark_delay = function "busy" -> 1000 | "error" -> 1500 | _ -> 0
let mark_state = ref "busy"
let mark_timer = Timer.create ()
let set_status state text =
  let status = el "status" in
  El.set_at (v "title") (Some text) status;
  El.set_at (v "aria-label") (Some text) status;
  Timer.cancel mark_timer;
  if state <> !mark_state then begin
    let show () =
      mark_state := state;
      Dom.set_text status (v (mark state));
      El.set_at (v "class") (Some (v state)) status in
    if mark_delay state <> 0 then Timer.after mark_timer ~ms:(mark_delay state) show
    else show ()
  end

(* The details of the status alone, the mark as it is (its delay going on) *)
let set_status_detail text =
  let status = el "status" in
  El.set_at (v "title") (Some text) status;
  El.set_at (v "aria-label") (Some text) status

(* Messages about what the user did: shown for a while, then faded out *)
let notice_timer = Timer.create ()
let notify ?(is_error = false) text =
  let notice = el "notice" in
  Dom.set_text notice text;
  El.set_class (v "error") is_error notice;
  El.set_class (v "shown") true notice;
  Timer.after notice_timer ~ms:(if is_error then 8000 else 4000) (fun () -> El.set_class (v "shown") false notice)

(* What is sent to the engine; held, in order (reversed here), while it is
   paused (the console: texpresso.pauseEngine(true)), the overlay alone
   showing the edits meanwhile *)
let held = ref None
let post_engine message =
  match !held with
  | Some l -> held := Some (message :: l)
  | None -> Option.iter (fun w -> Engine_messages.Page.post w message) !worker

(* (the button next to the engine: ⏸ pauses, ▶ resumes) *)
let show_paused on =
  match Document.find_el_by_id G.document (v "engine-pause") with
  | None -> ()
  | Some b ->
    Dom.set_text b (v (if on then "▶" else "⏸"));
    El.set_at (v "aria-pressed") (Some (v (string_of_bool on))) b;
    El.set_at (v "title") (Some (v (if on then "Resume the engine: the edits held are compiled"
                                    else "Pause the engine: edits are shown at once, not compiled"))) b

let pause_engine on =
  (match on, !held with
   | true, None -> held := Some []; notify (v "The engine is paused: edits are shown, not compiled.")
   | false, Some l -> held := None; List.iter post_engine (List.rev l); notify (v "The engine resumed.")
   | _ -> ());
  show_paused on
let engine_paused () = Option.is_some !held
let notify_error text = notify ~is_error:true text
let error_text = Js_error.describe
let disabled = El.Prop.bool (v "disabled")
let set_hidden e b = El.set_prop El.Prop.hidden b e
let contextmenu : Ev.Mouse.t Ev.type' = Ev.Type.create (v "contextmenu")

let download_url url name =
  let a = Dom.el "a" in
  El.set_prop (El.Prop.jstr (v "href")) url a;
  El.set_prop (El.Prop.jstr (v "download")) name a;
  El.click a;
  ignore (G.set_timeout ~ms:60000 (fun () -> Blob_url.revoke url))
let download ?type' name parts = download_url (Blob_url.create (Uint8.to_blob ?type' parts)) name

(* Settings of this browser (the ⚙ dialog): the place of the cursor in the
   preview (null until set: shown with the tags, see showCursor), the
   preview on the left, Vim keys, the theme (auto follows the system),
   crash reports, the topics open in the dialog, AI assistance (off
   until enabled; its provider, and the model chosen for each provider:
   see ai.ml, which keeps the keys) *)
let the_settings = lazy (Settings.load ~provider:(Jstr.v (List.hd Ai.providers).id))
let settings () = Lazy.force the_settings
let save_settings () = Settings.save (settings ())
let system_dark = lazy (Dom_more.Media_query.v "(prefers-color-scheme: dark)")
let is_dark () =
  match Settings.find (settings ()) Settings.theme with
  | Some t when Js.Str.equal t (v "dark") -> true
  | Some t when Js.Str.equal t (v "auto") -> Dom_more.Media_query.matches (Lazy.force system_dark)
  | _ -> false

(* A first visit: no project yet, not by a link (see the welcome in
   app_start.ml) *)
let first_visit = ref false

(* The editor (app_editor_view.ml): the CodeMirror EditorView, the file
   open in it *)
let the_editor : Cm.View.t option ref = ref None
let editor () = Option.get !the_editor
let the_open_path : Jstr.t option ref = ref None
let open_path () = !the_open_path
let is_open path = match !the_open_path with Some p -> Js.Str.equal p path | None -> false
(* path → EditorState of the text files (a Map) *)
let states : Cm.State.t Js_map.t = Js_map.create ()
(* path → the Y.Text of the state of a file of a shared project (a Map) *)
let state_texts : Yjs.text Js_map.t = Js_map.create ()
(* The paths edited, not yet saved in the project (a Set) *)
let edited = Js_set.create ()

(* Until the engine has the changes of the texts (rolled back for them),
   the tags are those of the texts before; a run over: taken *)
let changes_pending () =
  if not !busy then (changes_untaken := false; Js_set.clear untaken_paths);
  Timer.pending debounce || !dirty || Js_set.length edited > 0 || !changes_untaken
(* The same for the tags of a file: the changes of others do not move
   them (an edit past the run, taken without a rollback, stays untaken
   until the run ends) *)
let changes_pending_in path =
  if not !busy then (changes_untaken := false; Js_set.clear untaken_paths);
  Timer.pending debounce || !dirty || Js_set.mem edited path || Js_set.mem untaken_paths path
(* The texts of the edited files that the worker has, so that changes can
   be sent as patches (see app_editor.ml) *)
type sent_text = { mutable doc : Cm.Text.t; mutable ascii : bool; mutable changes : Cm.Changes.t option }
let sent_texts : sent_text Js.Tbl.t = Js.Tbl.create 16
(* The version of the texts sent to the worker (the output says which it
   is made of) *)
let text_version = ref 0
(* The parts of the editor's configuration that change: the theme, the
   keys, the spelling *)
let editor_theme = lazy (Cm.Compartment.create ())
let editor_keys = lazy (Cm.Compartment.create ())
let editor_spell = lazy (Cm.Compartment.create ())
(* The state of a file: the editor's for the file open *)
let editor_state path =
  if is_open path then Some (Cm.View.state (editor ())) else Js_map.find_opt states path
(* The functions of the sections that those before them call: set by
   their sections as they load *)
type hooks = {
  (* app_editor_view.ml: the state of a text file, made if need be *)
  mutable state_of : Jstr.t -> Cm.State.t;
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
  (* app_compile.ml: a question to the engine (see QUERY in complete.ml),
     its fields (None without an engine, or after 3 s); app_definitions.ml:
     a file of the bundle shown; whether the document loads a package at a
     line of a file *)
  mutable ask_engine : Engine_messages.Page.question -> Jstr.t list option Fut.t;
  mutable show_bundle_file : name:Jstr.t -> path:Jstr.t -> line:int -> column:int -> unit;
  mutable bundle_file : Jstr.t -> Brr.Tarray.uint8 option Fut.t;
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
  mutable dictionary_list : unit -> Json_value.t list Fut.t;
  mutable set_spell : unit -> unit;
}
let unset _ = failwith "App.hooks: not set"
let hooks = {
  state_of = unset; open_file = (fun _ _ _ -> unset ()); save_edits = unset; flush_edits = unset;
  send_cursor = unset; sent_whole = (fun _ _ -> unset ()); send_patches = unset; compile = unset;
  output_complete = unset; send_view = unset; drawn_page = unset; render_files = unset; ask_engine = unset;
  show_bundle_file = (fun ~name:_ ~path:_ ~line:_ ~column:_ -> unset ()); bundle_file = unset; package_loaded = (fun _ _ _ -> unset ());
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
let bundle_file name = hooks.bundle_file name
let package_loaded name line path = hooks.package_loaded name line path
let change_engine name = hooks.change_engine name

(* The panel in a corner and AI assistance in it (app_assistance.ml), once
   set up *)
let the_panel : Panel.t option ref = ref None
let the_assist : Assist.t option ref = ref None
let open_panel tab = Option.iter (fun (p : Panel.t) -> p.open_ (Some tab)) !the_panel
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
let hash_params () = Uri.Params.of_jstr (Jstr.slice ~start:1 (Dom_more.location_hash ()))

(* The key of the conversation of AI assistance about a project, kept in
   this browser *)
let ai_conversation_key id = Jstr.append (v "texpresso.ai.conversation.") id

(* BUNDLES of config.js: name → { title, ... } *)
let bundle_title name = match Config.bundle name with Some b -> Jstr.v b.title | None -> name

let session_set = Dom_more.session_set
let reload = Dom_more.reload

(* The sync of the project with a folder on disk or of Dropbox (sync.ml),
   if any *)
let folder_sync : Sync.t option ref = ref None

(* Files written by TeX: those of the current run (a Map: path → bytes),
   and those kept for the next visit ({ keep, files, over }, JSON) *)
let written : Tarray.uint8 Js_map.t = Js_map.create ()
let outputs () = written
let the_kept : Project.kept option ref = ref None
let kept () = Option.get !the_kept


let performance_now = Dom_more.performance_now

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
