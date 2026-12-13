(** The state the sections of the page share (app_*.ml, opened by each,
    set up in order by app_main.ml): the project open, the editor, the
    outputs of the engine, the preview, the compilation, the settings of
    this browser; and the hooks through which a section calls one set up
    after it. *)

(** {1 Helpers} *)

val v : string -> Jstr.t
(** [Jstr.v] *)

val preview_document : Brr.Document.t option ref
(** The document of the window of the preview, when detached *)

val el : string -> Brr.El.t
(** [document.getElementById(id)], else in {!preview_document} (null when
    missing, as in JavaScript) *)

val decode : Brr.Tarray.uint8 -> Jstr.t
(** UTF-8 bytes as text ([TextDecoder]) *)

val performance_now : unit -> float
(** [performance.now()] *)

val hash_params : unit -> Brr.Uri.Params.t
(** The parameters of the address after # (URLSearchParams) *)

val session_set : string -> Jstr.t -> unit
(** [sessionStorage.setItem] (failures ignored) *)

val reload : unit -> unit
(** The page loaded again *)

(** {1 The project} *)

val the_project : Project.t option ref
(** The project open (project.ml), once opened by app_start.ml *)

val project : unit -> Project.t
(** The project open (it must be) *)

val has_file : Jstr.t -> bool

val file : Jstr.t -> Brr.Tarray.uint8 option
(** The bytes of a file of the project *)

val main : unit -> Jstr.t option
(** The main file of the project, if any *)

val is_main : Jstr.t -> bool

val the_bundle : Engine_messages.bundle option ref
(** The bundle of the project (of BUNDLES in config.js), set by
    app_start.ml *)

val bundle : unit -> Engine_messages.bundle

val the_engine : Jstr.t ref
(** The engine of the project *)

val engine : unit -> Jstr.t

val the_engines : Jstr.t list ref
(** The engines the bundle allows *)

val engines : unit -> Jstr.t list

val engine_title : Jstr.t -> Jstr.t
(** The title of an engine (ENGINES of config.js) *)

val engine_names : unit -> Jstr.t list
(** All the engines of config.js *)

val bundle_title : Jstr.t -> Jstr.t
(** The title of a bundle (BUNDLES of config.js), else its name *)

val folder_sync : Sync.t option ref
(** The sync of the project with a folder on disk or of Dropbox (sync.ml),
    if any *)

val shared : unit -> Collab.shared option
(** The Shared of the project while it is shared and this tab edits it
    (collab.ml) *)

val set_shared : Collab.shared option -> unit

val shared_changed : (unit -> unit) ref
(** Called when the project starts or stops being shared here (the chat) *)

val chat_place : (unit -> unit) option ref
(** The place of the editor, the cursor or the selection, attached to a
    message of the chat (app_chat.ml) *)

val leaving : bool ref
(** The page opens again (another project, bundle or engine): nothing more
    is saved from it *)

val first_visit : bool ref
(** A first visit: no project yet, not by a link (see the welcome in
    app_start.ml) *)

(** {1 The outputs of the engine}

    For the current run (enum output_channel in driver/src/rmain.c: 2,
    SyncTeX in the former driver, is not read: the tags replace it). *)

val dvi : Output.t
val log : Output.t
val terminal : Output.t

val diag : Output.t
(** The diagnostics, in records (see diagnostics.ml) *)

val clock_log : Clock_log.t
(** The input clock: CHAN_CLOCK, CHAN_FILES, CHAN_CALLS (see {!clock_channels}) *)

val progress_out : Output.t
val progress : unit -> int option
(** How far the engine read (CHAN_PROGRESS in rmain.c): the clock of the
    next byte; None after a backtrack until it says *)

val channels : (int * Output.t) list
(** The outputs by channel number *)

val clock_channels : (int * (Clock_log.t -> int -> Brr.Tarray.uint8 -> unit)) list
(** The channels of the clock, written to {!clock_log} *)

val log_shown : unit -> Brr.Tarray.uint8
(** The bytes of the log shown *)

val diag_shown : unit -> Brr.Tarray.uint8
(** The bytes of the diagnostics shown *)

val problems : (int * Diagnostics.problem) list ref
(** The problems of the run shown, with their index in the order of the
    diagnostics then the log (app_problems.ml) *)

val sent_edits : Edits.t
(** The edits sent to the engine, by version (edits.ml): the places of the
    clock read before them move with them *)

val outputs : unit -> Brr.Tarray.uint8 Js_map.t
(** Files written by TeX in the current run (path → bytes) *)

val the_kept : Project.kept option ref
(** Files written by TeX kept for the next visit (see app_outputs.ml), set
    by app_start.ml *)

val kept : unit -> Project.kept

(** {1 The compilation} (app_compile.ml) *)

val worker : Brr_webworkers.Worker.t option ref
(** The worker of the engine, once started *)

val post_engine : Engine_messages.message -> unit
(** A message to the engine (held while it is paused). *)

val pause_engine : bool -> unit
(** The engine paused (true) or resumed: while paused, what is sent to it
    is held, then sent in order; the overlay alone shows the edits. *)

val engine_paused : unit -> bool

val busy : bool ref
(** Whether the engine works on the latest change *)

val dirty : bool ref
(** Whether a change waits to be sent *)

val debounce : Timer.t
(** The timer of the change waiting *)

val need_restart : bool ref
(** Whether the run must start again (main file changed...) *)

val fatal_message : Jstr.t option ref
(** The message of a run that failed (shown as a problem when TeX left no
    error, see app_problems.ml) *)

val last_edit : float ref
(** The time of the last edit ({!performance_now}) *)

val waiting_draw : int ref
(** The page waited for to be drawn (-1: none) *)

val text_version_of : (Xdv.doc, int) Weak_map.t
(** The version of the texts that a document of the output is made of *)

val pending_put : Js_set.t
(** The paths put since the files were last sent to the worker *)

val pending_remove : Js_set.t
(** The paths removed since then *)

val changes_untaken : bool ref
(** Changes sent, the engine not rolled back for them yet (app_tags.ml) *)

val untaken_paths : Js_set.t
(** The files of those changes *)

(** {1 The page} *)

val preview_detached : bool ref
(** The preview is in a window of its own (app_preview.ml) *)

val focus_preview_window : (unit -> unit) ref
(** That window brought to the front *)

val detach_preview : (bool -> unit) ref
(** The preview put in its window (true), or back (false) *)

val mark_state : string ref
(** The state of the document shown in the header: "busy", "ok" or
    "error" *)

val set_status : string -> Jstr.t -> unit
(** [set_status state details]: the mark of the state, which changes only
    when the state lasts, not at every keystroke (compiling shows after a
    second, errors after a moment, success at once); the details are its
    tooltip *)

val set_status_detail : Jstr.t -> unit
(** The details of the status alone, its mark as it is *)

val notify : ?is_error:bool -> Jstr.t -> unit
(** A message about what the user did: shown for a while, then faded out *)

val notify_error : Jstr.t -> unit
(** [notify ~is_error:true] *)

val error_text : Js_error.t -> Jstr.t
(** What an error says ({!Js_error.describe}), for a notice *)

val disabled : bool Brr.El.Prop.t
(** The disabled property (of buttons, inputs, fieldsets) *)

val set_hidden : Brr.El.t -> bool -> unit

val contextmenu : Brr.Ev.Mouse.t Brr.Ev.type'
(** The event of a right click (a context menu) *)

val download_url : Jstr.t -> Jstr.t -> unit
(** [download_url url name]: the browser saves url (a blob URL: revoked a
    minute later) as name *)

val download : ?type':Jstr.t -> Jstr.t -> Brr.Tarray.uint8 list -> unit
(** [download name parts]: the browser saves the bytes as name *)

val settings : unit -> Settings.t
(** The settings of this browser (the ⚙ dialog, settings.ml) *)

val save_settings : unit -> unit

val system_dark : Dom_more.Media_query.t lazy_t
(** The media query of a dark system theme *)

val is_dark : unit -> bool
(** Whether the page is dark (the theme, else the system's) *)

(** {1 The editor} (app_editor_view.ml) *)

val the_editor : Cm.View.t option ref
(** The CodeMirror EditorView *)

val editor : unit -> Cm.View.t

val the_open_path : Jstr.t option ref
(** The file open in the editor *)

val open_path : unit -> Jstr.t option

val is_open : Jstr.t -> bool

val states : Cm.State.t Js_map.t
(** path → EditorState of the text files *)

val state_texts : Yjs.text Js_map.t
(** path → the Y.Text of the state of a file of a shared project *)

val edited : Js_set.t
(** The paths edited, not yet saved in the project *)

val changes_pending_in : Jstr.t -> bool
(** Changes of the text of a file the engine has not taken yet (see
    changes_pending) *)

val changes_pending : unit -> bool
(** Changes of the texts the engine has not taken yet (its tags are those
    of the texts before them): to be compiled, or sent and not rolled back
    for (forgotten once no run goes on) *)

(** The text of an edited file that the worker has: changes are sent as
    patches of it (see app_editor.ml): the text, whether it is ASCII
    (offsets in bytes are those in UTF-16 units), the changes since. *)
type sent_text = { mutable doc : Cm.Text.t; mutable ascii : bool; mutable changes : Cm.Changes.t option }

val sent_texts : sent_text Js.Tbl.t
(** path → its text sent *)

val text_version : int ref
(** The version of the texts sent to the worker (the output says which it
    is made of) *)

val editor_theme : Cm.Compartment.t lazy_t
(** The compartments of the parts of the editor's configuration that
    change: the theme, the keys, the spelling *)

val editor_keys : Cm.Compartment.t lazy_t
val editor_spell : Cm.Compartment.t lazy_t

val editor_state : Jstr.t -> Cm.State.t option
(** The state of a file: the editor's for the file open, else of
    {!states} *)

(** {1 Hooks} *)

(** The functions of the sections that those set up before them call: set
    by their sections as they load ([hooks.x <- x]); calling one not set
    yet fails. *)
type hooks = {
  mutable state_of : Jstr.t -> Cm.State.t;
  (** app_editor_view.ml: the state of a text file, made if need be *)
  mutable open_file : Jstr.t option -> int option -> int option -> unit;
  (** app_views.ml: a file in the editor (none: no file), at a line and a
      column (in bytes from 1, as the engine has it) *)
  mutable save_edits : unit -> unit;
  (** app_editor.ml: the editor's texts into the project *)
  mutable flush_edits : unit -> unit;
  (** app_editor.ml: the edits sent to the worker *)
  mutable send_cursor : unit -> unit;
  (** app_editor.ml: the cursor sent to the engine *)
  mutable sent_whole : Jstr.t -> int -> unit;
  (** app_editor.ml: a text sent whole, at a version *)
  mutable send_patches : unit -> bool;
  (** app_editor.ml: the patches of the edits sent (whether any) *)
  mutable compile : unit -> unit;
  (** app_compile.ml: a compilation of the latest files *)
  mutable output_complete : unit -> bool;
  (** app_compile.ml: whether the output drawn is that of a finished run
      (the pages after the last one are not those of a run going on) *)
  mutable send_view : unit -> unit;
  (** app_compile.ml: the pages in view sent to the engine (when they
      changed) *)
  mutable drawn_page : unit -> unit;
  (** app_compile.ml: the page waited for drawn (see {!waiting_draw}), told
      the engine *)
  mutable render_files : unit -> unit;
  (** app_files.ml: the files pane *)
  mutable ask_engine : Engine_messages.Page.question -> Jstr.t list option Fut.t;
  (** app_compile.ml: a question to the engine (see QUERY in complete.ml),
      its fields (None without an engine, or after 3 s) *)
  mutable show_bundle_file : name:Jstr.t -> path:Jstr.t -> line:int -> column:int -> unit;
  (** app_definitions.ml: a file of the bundle shown *)
  mutable bundle_file : Jstr.t -> Brr.Tarray.uint8 option Fut.t;
  (** app_definitions.ml: the contents of a file of the bundle (None:
      missing) *)
  mutable package_loaded : Jstr.t -> int -> Jstr.t -> bool Fut.t;
  (** app_definitions.ml: whether the document loads a package at a line of
      a file *)
  mutable show_in_preview : unit -> bool;
  (** app_tags.ml: the line of the cursor shown in the preview (whether it
      could be) *)
  mutable change_engine : Jstr.t -> unit;
  (** app_settings.ml: the project compiled with another engine (asked
      first) *)
  mutable spell_mode : unit -> string;
  (** app_spelling.ml: the mode of the spelling *)
  mutable dictionary_list : unit -> Json_value.t list Fut.t;
  (** app_spelling.ml: the dictionaries there are (of
      vendor/dictionaries/index.json: [{ file, code, name, license... }]) *)
  mutable set_spell : unit -> unit;
  (** app_spelling.ml: the spelling set again *)
}

val hooks : hooks

(** The hooks, called: *)

val state_of : Jstr.t -> Cm.State.t
val open_file : ?line:int -> ?column:int -> Jstr.t -> unit
val save_edits : unit -> unit
val flush_edits : unit -> unit
val send_cursor : unit -> unit
val compile : unit -> unit
val render_files : unit -> unit
val ask_engine : Engine_messages.Page.question -> Jstr.t list option Fut.or_error
val show_bundle_file : name:Jstr.t -> path:Jstr.t -> line:int -> column:int -> unit
val bundle_file : Jstr.t -> Brr.Tarray.uint8 option Fut.t
val package_loaded : Jstr.t -> int -> Jstr.t -> bool Fut.t
val change_engine : Jstr.t -> unit

(** {1 The preview} (app_preview.ml) *)

val the_viewer : Render.viewer option ref
(** The viewer of the document *)

val viewer : unit -> Render.viewer

val the_preview : Preview.t option ref
(** The pages in the preview *)

val preview : unit -> Preview.t

val the_overlay : Overlay.t option ref
(** The overlay of the edits not compiled yet *)

val zoom_mode : Project.zoom -> Preview.mode
(** The zoom kept in the meta of the project, as a mode of the preview
    ({!Preview.mode_of}) *)

val mode_zoom : Preview.mode -> Project.zoom
(** A mode of the preview, as the meta keeps it ({!Preview.mode_js}) *)

val same_zoom : Project.zoom -> Project.zoom -> bool
(** [===] of the values kept *)

(** {1 Assistance} (app_assistance.ml) *)

val the_panel : Panel.t option ref
(** The panel in a corner, once set up *)

val the_assist : Assist.t option ref
(** AI assistance in the panel, once set up *)

val open_panel : string -> unit
(** The panel open at a tab *)

val ask_ai : Jstr.t -> unit
(** A question in the AI tab (the quick actions) *)

val ai_conversation_key : Jstr.t -> Jstr.t
(** The key of the conversation of AI assistance about a project (of its
    id), kept in this browser *)

val report_crash : (string -> Jstr.t -> Jstr.t -> unit) ref
(** A crash of the page, the engine or the worker, reported unless turned
    off (crashes.ml, set up in app_start.ml): kind, message, stack *)
