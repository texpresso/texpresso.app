(** A folder of Dropbox a project is synced with, both ways: a remote of
    sync.ml, and the Dropbox account of this browser, for app_folder.ml.

    Login is OAuth 2 with PKCE: no secret, nothing on our server. A window
    logs in on dropbox.com, which sends it back to dropbox.html with a
    code, passed on through a BroadcastChannel. The tokens (an access token
    for 4 hours, a refresh token for good) are kept in this browser, for
    all its projects. The app key is that of config.js (DROPBOX).

    A file's stamp is its revision (rev). The folder is listed once, then
    only its changes (a cursor); a long poll on the cursor says when it
    changes. The answers of the API, the account and the errors
    (DropboxError: an Error with status, summary, retryAfter) are values of
    JavaScript. *)

val connect : unit -> Jv.t Fut.or_error
(** Log in, in a window (from a click: popups are allowed then): the
    account. *)

val connected : unit -> (bool, Jv.Error.t) result Fut.t
(** Whether this browser has an account. *)

val account_name : unit -> (Jv.t, Jv.Error.t) result Fut.t
(** The name of the account (a string), or null. *)

val disconnect : unit -> (unit, Jv.Error.t) result Fut.t
(** Revoke the tokens, forget the account. *)

val folders : Jv.t -> (Jv.t, Jv.Error.t) result Fut.t
(** The folders in a folder ("" the top): [[{ name, path }]]. *)

val create_folder : Jv.t -> (Jv.t, Jv.Error.t) result Fut.t
(** Make a folder: its path as Dropbox writes it. *)

val remote : Jv.t -> Sync.remote
(** The folder of a link ([{ kind: 'dropbox', path, base, prefer }]), as a
    remote. *)

val dropbox_paths : Jv.t -> (Jstr.t list, Jv.Error.t) result Fut.t
(** The paths of a folder that are synced (for the first link). *)

(** {1 For the other modules} *)

val base64url : Brr.Tarray.uint8 -> Jstr.t
(** Base64url, without padding. *)

val random_bytes : int -> Brr.Tarray.uint8
(** [crypto.getRandomValues] of n bytes. *)
