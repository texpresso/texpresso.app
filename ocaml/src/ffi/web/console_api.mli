(** The app as the console and the tests see it (window.texpresso, set by
    app_main.ml): OCaml functions and values, made functions and objects
    of JavaScript here. *)

(** An output of the engine (texpresso.outputs()): the bytes written, those
    shown, its version. *)
type output = {
  shown : unit -> Brr.Tarray.uint8;
  data : unit -> Brr.Tarray.uint8;
  version : unit -> int;
}

(** The action of a link of the preview. *)
type action = Uri of Jstr.t | Dest of Jstr.t

(** The preview (texpresso.preview). *)
type preview = {
  goto : int -> unit;
  point_at : float -> float -> (int * float * float) option;
  (** pointAt(x, y): [{ index, x, y }] or null *)
  link_at : float -> float -> action option option;
  (** linkAt(x, y): [{ action }] (action: [{ uri }], [{ dest }] or null) or
      null for no link *)
  count : unit -> int;
  current : unit -> int;
  last : unit -> float;
  scale : unit -> float;
  mode : unit -> Brr.Json.t;
  set_mode : Brr.Json.t -> unit;
  glyphs : int -> (int * (int * float * float) array) option; (* page (-1: of the overlay) → its index, code, x, baseline of its glyphs drawn last *)
}

(** The layout (texpresso.layout()). *)
type layout = { mode : string; orient : string; view : string option }

(** A shared project (texpresso.shared()). *)
type shared = {
  peers : int;
  users : Collab_protocol.User.t list;
  kept : Collab_protocol.Room.t option;
}

(** How a run ended (run(name)): true or false (success), or
    [{ fatal }]. *)
type run_end = Success of bool | Fatal of Jstr.t

(** The PDF exported (exportPdf()): [{ pdf, log, left }], pdf null if
    none. *)
type export = { pdf : Brr.Tarray.uint8 option; log : Jstr.t; left : Jstr.t list }

(** A problem (problems()): [{ severity, file, line, column, message,
    error, i }], file, line, column and error null when unknown; those of
    the log ([of_log]) without column nor error. *)
type problem = {
  i : int;
  severity : string;
  file : Jstr.t option;
  line : int option;
  column : int option;
  message : Jstr.t;
  error : int option;
  of_log : bool;
}

type t = {
  project : Exports.t;
  (** The project as an object of JavaScript (see Project_api); setFile
      and removeFile call its put and remove *)
  share : unit -> Idb.value option;
  (** The share of the project *)
  share_link : Collab_protocol.Share.t -> Jstr.t;
  open_file : Jstr.t option -> int option -> int option -> unit;
  (** openFile(path, line, column), each may be null *)
  compile : unit -> unit Fut.t;
  idle : unit -> unit Fut.t;
  get_text : unit -> Jstr.t;
  caret_state : unit -> Jstr.t; (* why the caret is or is not in the preview *)
  set_text : Jstr.t -> unit;
  editor : Cm.View.t;
  preview : preview;
  render_pages : unit -> int Fut.t;
  run : Jstr.t -> run_end Fut.or_error;
  (** run(name): rejects with an Error of the failure *)
  add_files : into:Jstr.t -> (Jstr.t * Brr.Tarray.uint8) list -> unit Fut.or_error;
  (** addFiles([[path, data]...], { into }): data bytes, or a string (its
      UTF-8) *)
  project_zip : unit -> Brr.Blob.t Fut.or_error;
  slides : unit -> bool;
  project_class : Exports.t;
  (** texpresso.Project *)
  open_project : Jstr.t -> unit;
  layout : unit -> layout;
  set_view : string -> unit;
  set_keyboard : float -> unit;
  settings : Json_value.t;
  (** An object that reads and writes the settings *)
  shared : unit -> shared option;
  start_sharing : unit -> unit Fut.or_error;
  stop_sharing : unit -> unit Fut.or_error;
  dvi : unit -> Brr.Tarray.uint8;
  log : output;
  terminal : output;
  diag : output;
  dvi_output : output;
  (** outputs(): [{ log, terminal, diag, dvi }] *)
  preview_at : Jstr.t -> int -> int option;
  (** previewAt(path, line): null for a falsy path *)
  pages_showing : Jstr.t -> int -> int -> int list;
  (** pagesShowing(path, line0, line1): [] for a falsy path *)
  show_in_preview : unit -> bool;
  ask_engine : Engine_messages.Page.question -> Jstr.t list option Fut.t;
  (** askEngine({ kind, path, line, column, arg, flag }): the fields of the
      answer, or null *)
  go_to_definition : int option -> unit Fut.t;
  go_back : unit -> bool;
  outline : unit -> Json_value.t list;
  go_to_source : int * float * float -> unit;
  (** goToSource({ index, x, y }) *)
  problems : unit -> problem list;
  worker : unit -> Brr_webworkers.Worker.t option;
  pause_engine : bool -> unit;  (** texpresso.pauseEngine(on) *)
  engine_paused : unit -> bool;
  written : unit -> Brr.Tarray.uint8 Js_map.t;
  kept : unit -> Idb.value;
  folder_sync : unit -> bool;
  (** folderSync(): {} or null *)
  github : unit -> Jstr.t option;
  (** github(): [{ where }] or null *)
  seeds : unit -> (Jstr.t * Brr.Tarray.uint8) list;
  (** seeds(): an object, path -> bytes *)
  export_pdf : download:bool -> export option Fut.t;
  (** exportPdf({ download }): download unless false; null if no PDF *)
}

val register : t -> unit
(** [window.texpresso]: project, openFile, compile, idle, getText, caretState,
    setText, editor, preview, renderPages, run, setFile, removeFile,
    addFiles, projectZip, slides, Project, openProject, layout, setView,
    setKeyboard, settings, shared, startSharing, stopSharing, shareLink,
    dvi, outputs, previewAt, pagesShowing, showInPreview, askEngine,
    goToDefinition, goBack, outline, goToSource, problems, worker, written,
    kept, folderSync, github, seeds, exportPdf. *)
