(** Dropbox's API over HTTP (see dropbox.ml): its requests, made with
    fetch (the headers an object, the body a string, bytes or a form), the
    JSON of their arguments and of the answers, decoded here, and its
    errors (DropboxError: an Error with status, summary, retryAfter). Also
    the window that logs in on dropbox.com and the channel that brings its
    code back. *)

(** {1 Requests} *)

type response

type body =
  | No_body
  | Form of (string * Jstr.t) list   (** application/x-www-form-urlencoded *)
  | Text of Jstr.t
  | Bytes of Brr.Tarray.uint8

val post : Jstr.t -> headers:(string * Jstr.t) list -> body -> response Fut.or_error
(** [fetch(url, { method: 'POST', headers, body })] *)

val ok : response -> bool
val status : response -> int
val retry_after : response -> float
(** Its header Retry-After, in seconds (0 if none). *)

type json
(** An answer of the API. *)

val json : response -> json Fut.or_error
val text : response -> Jstr.t Fut.or_error
val bytes : response -> Brr.Tarray.uint8 Fut.or_error

(** {1 Arguments} *)

type arg
(** An argument of an endpoint, as JSON. *)

val list_folder : ?include_deleted:bool -> path:Jstr.t -> recursive:bool -> unit -> arg
(** files/list_folder *)

val cursor : Jstr.t option -> arg
(** files/list_folder/continue *)

val path : Jstr.t -> arg
(** files/download *)

val upload : path:Jstr.t -> update:Jstr.t option -> arg
(** files/upload, without autorename, mute, strict about conflicts: adds
    the file, or replaces its revision [update]. *)

val delete : path:Jstr.t -> parent_rev:Jstr.t option -> arg
(** files/delete_v2 *)

val create_folder : Jstr.t -> arg
(** files/create_folder_v2, without autorename *)

val longpoll : cursor:Jstr.t -> timeout:int -> arg
(** files/list_folder/longpoll *)

val to_json : arg -> Jstr.t
(** [JSON.stringify] *)

val header : arg option -> Jstr.t
(** For the header Dropbox-API-Arg: JSON in ASCII ([null] if none). *)

(** {1 Answers} *)

(** OAuth tokens (oauth2/token) *)
type token = { access_token : Jstr.t; expires_in : float; refresh_token : Jstr.t }

val token : json -> token

val token_error : json -> Jstr.t option
(** The error of an answer of oauth2/token: its description, else its
    code. *)

val empty : json
(** [{}] *)

(** An entry of a folder. *)
type entry = {
  tag : Jstr.t;          (** "file", "folder", "deleted" *)
  name : Jstr.t;
  path_lower : Jstr.t;
  path_display : Jstr.t;
  rev : Jstr.t;          (** of a file *)
  size : float;
}

(** files/list_folder (and its continuation) *)
type listing = { entries : entry list; cursor : Jstr.t option; has_more : bool }

val listing : json -> listing

val rev : json -> Jstr.t
(** Of the metadata of a file (files/upload). *)

val metadata_path : json -> Jstr.t
(** [metadata.path_display] (files/create_folder_v2). *)

val account_name : json -> Jstr.t option
(** The email of an account (users/get_current_account), else its display
    name. *)

(** files/list_folder/longpoll *)
type changes = { changes : bool; backoff : float option (** seconds *) }

val changes : json -> changes

val error_summary : Jstr.t -> Jstr.t
(** The error_summary of the body of an error, else the body. *)

(** {1 Errors} *)

val error : ?retry:float -> int -> Jstr.t option -> Jv.Error.t
(** [error status summary]: a DropboxError ("Dropbox: summary", or "HTTP
    status" without one), with its [retryAfter] in seconds. *)

val error_status : Jv.Error.t -> int option
(** The status of a DropboxError (None: another error). *)

val error_summary_of : Jv.Error.t -> Jstr.t
(** The summary of a DropboxError, as a string (["undefined"] for another
    error). *)

(** {1 Logging in} *)

val authorize_url : Jstr.t -> (string * Jstr.t) list -> Jstr.t
(** The address of the page of login with these query parameters. *)

val open_window : Jstr.t -> name:string -> features:string -> bool
(** [window.open(url, name, features)]: whether it opened (not blocked). *)

(** What the login window passes on (dropbox.html). *)
type redirect = {
  state : Jstr.t option;   (** of the request it answers *)
  error : Jstr.t option;   (** "access_denied"... *)
  code : Jstr.t;
}

val listen : string -> (redirect -> unit) -> (unit -> unit)
(** [listen channel f]: [f] with each message of the BroadcastChannel
    [channel]; the function closes it. *)
