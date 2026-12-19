(** What the view of the VS Code extension (vscode_view.ml) uses of its
    webview, typed: the messages of the extension (vscode_protocol.ml),
    the engine's worker (the app's, from blobs: the webview's files are not
    available to its workers), its cache of the files of the servers. *)

(** {1 The extension} *)

val tell : Vscode_protocol.to_extension -> unit

val on_error : (string -> unit) -> unit
(** The errors not caught in the page (they are not in VS Code's logs) *)

val on_message : (Vscode_protocol.to_view -> unit) -> unit

val expose_files : (string -> Brr.Tarray.uint8 option) -> unit
(** For the tests: texpressoViewFile(path), the bytes of a file of the view
    (null if none) *)

(** {1 The engine's worker} *)

type worker

type need
(** A question of the worker: a file of the project *)

(** What it says (worker.ml) *)
type said =
  | Output of { channel : int; offset : int; data : Brr.Tarray.uint8 }
  | Ready
  | Console of { level : string; text : string }
  (** what it writes to its console: log, warn or error *)
  | Load of { id : Jv.t; path : string } (** a file of media/app/: those of minted *)
  | File of { name : string; data : Brr.Tarray.uint8 } (** a file of the bundle, for the pages *)
  | Need of { id : need; paths : Jstr.t list }
  (** a file of the project the engine looks up: the first of these paths
      found, answered by {!provided} *)
  | Page
  | Done
  | Failed of string
  | Answer of { qid : int; fields : Jstr.t list option }
  (** the answer to {!query} (None: no engine to ask, or the run ended) *)
  | Converged  (** the passes at the end of the document settled *)
  | Passes  (** they run again: the bibliography changed *)
  | Other

val start_worker : app:string -> engine:string -> bundle:Jv.t -> (said -> unit) ->
  (worker, Jv.Error.t) result Fut.t
(** The worker of the engine (xetex, luatex) with the files of media/app/
    (app, its address), the bundle (as the BUNDLES of config.js) *)

val provided : worker -> need -> (Jstr.t * Brr.Tarray.uint8) option -> unit
(** The answer to [Need] *)

val send_files : worker -> version:int -> Jv.t -> unit
(** path → text or contents *)

val patch : worker -> version:int -> Jstr.t -> (int * int * Brr.Tarray.uint8) list -> unit
(** An edit of a file sent: its bytes [from, to) replaced, in order (as
    Uint8.splice) *)

val view : worker -> page:float -> last:float -> unit
(** The page shown (index), whose display comes first, and the last one in
    the viewport (infinity: the space after the pages too) *)

val start : worker -> Jstr.t -> unit
(** A run of the main file *)

val query : worker -> qid:int -> kind:int -> path:Jstr.t -> line:int -> column:int -> arg:Jstr.t -> flag:int -> unit
(** A question to the engine about a place (tex_query in rmain.c, see
    worker.ml), answered by [Answer] (maybe later: the run goes to the
    place) *)

val converge : worker -> bool -> unit
(** The passes at the end of the document on (until they settle) or off *)

val bibliography : worker -> bool -> unit
(** Whether the passes turn on by themselves when the bibliography changes *)

val drawn : worker -> unit
val cursor : worker -> Jstr.t -> int -> unit
(** The cursor of the editor: file, offset in bytes *)

val loaded : worker -> Jv.t -> (string, Jv.Error.t) result -> unit
(** The answer to a Load *)

(** {1 The page} *)

val use_cache : unit -> unit Fut.t
(** fetch, in the page, keeps the files of the servers (as the app's
    service worker does) *)

val count_cache : unit -> (int, Jv.Error.t) result Fut.t

val fetch_text : string -> (string, Jv.Error.t) result Fut.t

val set_base : Jstr.t -> unit
(** [globalThis.texpresso_base]: the address of the app's files (media/app/
    in the webview), against which its imports are resolved (Js.url) *)
