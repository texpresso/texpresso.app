(** What the extension (vscode_extension.ml) uses of the API of VS Code,
    typed. Positions as VS Code has them: lines from 0, characters in
    UTF-16 units. *)

type uri
type document
type editor
type folder
type column
type context
type disposable

type position = { line : int; character : int }
type range = { start : position; stop : position }

(** {1 Text} (columns: VS Code counts UTF-16 units, the tags code points,
    the engine bytes) *)

val code_points : Jstr.t -> int -> int
(** The code points of the first units of a text *)

val units : Jstr.t -> int -> int
(** The units of the first code points of a text *)

val utf8_length : Jstr.t -> int
val units_of_bytes : Jstr.t -> int -> int
(** The units of the first bytes (UTF-8) of a text *)

(** {1 The workspace} *)

val join : uri -> string -> uri
val uri_key : uri -> string
val parse_uri : string -> uri

val config_string : string -> string
(** A setting of texpresso. *)

val config_bool : string -> bool

val config_json : section:string -> string -> Json_value.t
(** A setting of a section (texpresso, latex-workshop...), as it is
    (undefined if none) *)

val on_config : (unit -> unit) -> disposable
(** When the settings change *)

val uri_path : uri -> string
(** Its path (/ separated, from the root; /C:/... on Windows) *)

val uri_scheme : uri -> string
val with_path : uri -> string -> uri
(** The same scheme and authority, another path *)

val parse_json : Brr.Tarray.uint8 -> Json_value.t
(** The JSON of a file (null if it is not) *)

val folder_of : uri -> folder option
(** Its workspace folder; for a file of none (opened alone), the directory
    of the first such file it is below (None for an unsaved file) *)

val same_folder : folder -> folder -> bool
val folder_uri : folder -> uri
val relative : uri -> Jstr.t
(** The path of a file in its folder *)

val documents : unit -> document list
(** Those open *)

val open_document : uri -> (document, Jv.Error.t) result Fut.t
val read_directory : uri -> (string * int) list Fut.t
(** Its entries: name, and type (1 file, 2 directory, 64 a link); none
    if it cannot be read *)

type watch = Created | Changed | Deleted
val watch : folder -> (watch -> uri -> unit) -> disposable
(** The changes of the files below the folder *)

val watch_uri : uri -> recursive:bool -> (watch -> uri -> unit) -> disposable
(** The changes of the files of a directory (outside the workspace too),
    below it with recursive *)

val watch_file : uri -> (watch -> uri -> unit) -> disposable
(** The changes of a file (outside the workspace too) *)

val dispose : disposable -> unit
val read_file : uri -> Brr.Tarray.uint8 option Fut.t
val write_file : uri -> string -> unit
val insert : uri -> (position * string) list -> bool Fut.t
(** Texts inserted in a document, as an edit of the workspace *)

type change = { range : range; text : Jstr.t }
(** A change of a document: the range replaced (in the text before the
    changes of its event), the text put there *)

val on_change : (document -> change list -> unit) -> disposable
(** The changes of an event: they do not overlap, in no given order *)

val on_selection : (editor -> unit) -> disposable
val on_active_editor : (editor option -> unit) -> disposable

(** {1 Documents and editors} *)

val uri : document -> uri
val text : document -> Jstr.t
val text_to : document -> position -> Jstr.t
(** From the start *)

val text_in : document -> range -> Jstr.t

val line_count : document -> int
val line_text : document -> int -> Jstr.t
val position_at : document -> int -> position
val word_at : document -> position -> range option
val same_document : document -> document -> bool

val active_editor : unit -> editor option
(** (None while a webview has the focus) *)

val visible_editors : unit -> editor list
val document : editor -> document
val selection : editor -> position * position
(** anchor, head *)

val set_selection : editor -> position -> position -> unit
val reveal : editor -> range -> unit
(** In the center if not on screen *)

val column : editor -> column
val show : ?column:column -> document -> (editor, Jv.Error.t) result Fut.t
(** Shown, focused *)

val replace_selection : editor -> Jstr.t -> unit
val command : string -> unit
(** Run, without arguments *)

val symbols_text : uri -> string Fut.t
(** The names of the symbols of a document, those nested in each in
    parentheses: "A (b, c), D" (the tests) *)

val completion_labels : uri -> position -> string list Fut.t
val definition_targets : uri -> position -> (string * position) list Fut.t
(** (uri_key, start) *)

val hover_texts : uri -> position -> string list Fut.t
(** (tests) What VS Code's providers give at a place of a document *)

val error_message : string -> unit
val open_external : Jstr.t -> unit

val quick_pick : placeholder:string -> (string * string * string) list -> int option Fut.t
(** The index of the item chosen (label, description, detail), if any *)

val info_message : string -> unit

(** {1 Languages} *)

type token
(** The cancellation of a question of VS Code *)

val cancelled : token -> bool

type completion_kind = Function | Keyword | Class | Variable | Reference | Text | Module | Snippet

type completion = {
  label : Jstr.t;
  ckind : completion_kind;
  detail : Jstr.t;
  sort : Jstr.t;  (** the order among those matching as well *)
  range : range option;  (** replaced; None: the word before the cursor *)
  documentation : string option;  (** markdown *)
  resolve : (unit -> string option Fut.t) option;  (** its documentation, when shown *)
}

val completions :
  language:string -> triggers:string list ->
  (document -> position -> token -> (completion list * bool) option Fut.t) -> disposable
(** A completion provider: the items and whether they are incomplete (asked
    again as the name is typed) *)

type location = { target : uri; at : range }

val definitions : language:string -> (document -> position -> token -> location list Fut.t) -> disposable
val hovers : language:string -> (document -> position -> token -> (string * range) option Fut.t) -> disposable
(** A hover provider: markdown (its command: links trusted) *)

val content_provider : scheme:string -> (uri -> Jstr.t option Fut.t) -> disposable
(** The texts of the documents of a scheme (read only) *)

val command_uri : string -> Json_value.t -> string
(** A link running a command with an argument (a value of JSON), for
    markdown *)

(** {1 Problems} *)

type severity = Error | Warning | Information
type diagnostics

val diagnostics : string -> diagnostics
val set_diagnostics : diagnostics -> (uri * (range * Jstr.t * severity) list) list -> unit
(** Those of each file, replacing all *)

val disposable_of_diagnostics : diagnostics -> disposable

(** {1 The status bar} *)

type status
val status_item : command:string -> status
(** {1 An output channel (View > Output)} *)

type output
val output_channel : string -> output
val append_line : output -> string -> unit
val disposable_of_output : output -> disposable

val set_status : status -> string option -> unit
(** Shown with this text, or hidden *)

val disposable_of_status : status -> disposable

(** {1 Symbols} *)

type symbol_kind = Module | Object
type symbol = { name : Jstr.t; detail : string; kind : symbol_kind; range : range; head : range; children : symbol list }

val document_symbols : language:string -> (document -> symbol list Fut.t) -> disposable

(** {1 A webview panel, beside} *)

type panel

val panel : string -> title:string -> resources:uri list -> panel
val webview_uri : panel -> uri -> string
val csp_source : panel -> string
val set_html : panel -> string -> unit
val post : panel -> Jv.t -> unit
val on_message : panel -> (Jv.t -> unit) -> unit
val on_dispose : panel -> (unit -> unit) -> unit
val reveal_panel : panel -> unit
val dispose_panel : panel -> unit
(** Closed (its on_dispose then) *)

(** {1 The bundle of the extension} *)

type bundle = { name : string; title : string; json : Jv.t; luatex : bool; origins : string list }
(** As the BUNDLES of config.js (for the view), whether it has a LuaTeX
    format, the origins of its addresses *)

val read_bundles : uri -> (bundle * bundle list, Jv.Error.t) result Fut.t
(** The bundles of media/app/bundle.json (pack.sh): the default one, all *)

(** {1 The extension} *)

val extension_uri : context -> uri
val subscribe : context -> disposable -> unit
val command_handler : string -> (unit -> unit) -> disposable
val command_handler_json : string -> (Json_value.t -> unit) -> disposable
(** With its argument (that of command_uri) *)

val execute_command : string -> unit
(** A command run, as from the palette (tests) *)

val activate : (context -> unit) -> unit
(** The function VS Code calls *)

(** {1 Timers} *)

type timer
val set_timeout : int -> (unit -> unit) -> timer
val clear_timeout : timer -> unit

val now : unit -> float
(** Date.now () *)
