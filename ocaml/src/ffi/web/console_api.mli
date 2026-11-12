(** The app as the console and the tests see it (window.texpresso, set by
    app_main.ml): OCaml functions and values, made functions and objects
    of JavaScript here. Values given as [Jv.t] are those of sections not
    typed yet (wave B of the FFI extraction): passed as they are. *)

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
}

(** The layout (texpresso.layout()). *)
type layout = { mode : string; orient : string; view : string option }

(** A shared project (texpresso.shared()). *)
type shared = {
  peers : int;
  users : Collab_protocol.User.t list;
  kept : Collab_protocol.Room.t option;
}

type t = {
  project : Jv.t;
  (** The project as an object of JavaScript (see project_js.ml); setFile
      and removeFile call its put and remove *)
  share : unit -> Idb.value option;
  (** The share of the project *)
  share_link : Collab_protocol.Share.t -> Jstr.t;
  open_file : Jstr.t option -> int option -> int option -> unit;
  (** openFile(path, line, column), each may be null *)
  compile : unit -> unit Fut.t;
  idle : unit -> Jv.t;
  get_text : unit -> Jstr.t;
  set_text : Jstr.t -> unit;
  editor : Cm.View.t;
  preview : preview;
  render_pages : unit -> Jv.t;
  run : Jv.t -> Jv.t;
  add_files : into:Jstr.t -> (Jstr.t * Jv.t) list -> unit Fut.or_error;
  (** addFiles([[path, bytes]...], { into }) *)
  project_zip : unit -> Brr.Blob.t Fut.or_error;
  slides : unit -> bool;
  project_class : Jv.t;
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
  (** outputs(): [{ log, terminal, diag }] *)
  preview_at : Jstr.t -> int -> int option;
  (** previewAt(path, line): null for a falsy path *)
  pages_showing : Jstr.t -> int -> int -> int list;
  (** pagesShowing(path, line0, line1): [] for a falsy path *)
  show_in_preview : unit -> bool;
  ask_engine : Json_value.t -> Json_value.t Fut.t;
  go_to_definition : int option -> unit Fut.t;
  go_back : unit -> bool;
  outline : unit -> Json_value.t list;
  go_to_source : int * float * float -> unit;
  (** goToSource({ index, x, y }) *)
  problems : unit -> Jv.t list;
  worker : unit -> Brr_webworkers.Worker.t option;
  written : unit -> Brr.Tarray.uint8 Js_map.t;
  kept : unit -> Idb.value;
  folder_sync : unit -> bool;
  (** folderSync(): {} or null *)
  github : unit -> Jstr.t option;
  (** github(): [{ where }] or null *)
  seeds : unit -> Jv.t;
  export_pdf : download:bool -> Jv.t Fut.t;
  (** exportPdf({ download }): download unless false *)
}

val register : t -> unit
(** [window.texpresso]: project, openFile, compile, idle, getText,
    setText, editor, preview, renderPages, run, setFile, removeFile,
    addFiles, projectZip, slides, Project, openProject, layout, setView,
    setKeyboard, settings, shared, startSharing, stopSharing, shareLink,
    dvi, outputs, previewAt, pagesShowing, showInPreview, askEngine,
    goToDefinition, goBack, outline, goToSource, problems, worker, written,
    kept, folderSync, github, seeds, exportPdf. *)
