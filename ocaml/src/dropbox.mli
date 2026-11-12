(** A folder of Dropbox a project is synced with, both ways: a remote of
    sync.ml, and the Dropbox account of this browser, for app_folder.ml.

    Login is OAuth 2 with PKCE: no secret, nothing on our server. A window
    logs in on dropbox.com, which sends it back to dropbox.html with a
    code, passed on through a BroadcastChannel. The tokens (an access token
    for 4 hours, a refresh token for good) are kept in this browser, for
    all its projects. The app key is that of config.js (DROPBOX).

    A file's stamp is its revision (rev). The folder is listed once, then
    only its changes (a cursor); a long poll on the cursor says when it
    changes. The errors are DropboxErrors (see {!Dropbox_api}). *)

val connect : unit -> unit Fut.or_error
(** Log in, in a window (from a click: popups are allowed then). *)

val connected : unit -> bool Fut.or_error
(** Whether this browser has an account. *)

val account_name : unit -> Jstr.t option Fut.or_error
(** The name of the account (its email), if any. *)

val disconnect : unit -> unit Fut.or_error
(** Revoke the tokens, forget the account. *)

(** A folder of Dropbox. *)
type folder = { name : Jstr.t; path : Jstr.t (** as Dropbox writes it *) }

val folders : Jstr.t -> folder list Fut.or_error
(** The folders in a folder ("" the top), in the order of their names. *)

val create_folder : Jstr.t -> Jstr.t Fut.or_error
(** Make a folder: its path as Dropbox writes it. *)

val remote : Jstr.t -> Sync.remote
(** The folder of this path (that of a link [{ kind: 'dropbox', path,
    base, prefer }]), as a remote. *)

val dropbox_paths : Jstr.t -> Jstr.t list Fut.or_error
(** The paths of a folder that are synced (for the first link). *)

(** {1 For the other modules} *)

val base64url : Brr.Tarray.uint8 -> Jstr.t
(** Base64url, without padding. *)

val random_bytes : int -> Brr.Tarray.uint8
(** [crypto.getRandomValues] of n bytes. *)
