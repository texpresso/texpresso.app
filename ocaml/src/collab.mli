(** Shared projects: the files of a project, edited by several browsers at
    once (app_sharing.ml). Peers connect directly to each other (WebRTC);
    the signalling server (cloudflare/worker.js) only relays the messages
    that set up these connections, encrypted with a key that only the peers
    have.

    The files are a Yjs document: files (path → Y.Text for text,
    Uint8Array otherwise) and meta (main, name, bundle, engine). It is kept
    in IndexedDB, next to the project, which mirrors it: changes from other
    peers are put in the project, and changes of the project made outside
    of the editor are put in the document. The editor edits the Y.Text of
    the open file directly (yCollab, app_editor_view.ml).

    With a mailbox (mailbox.ml), the changes can be kept on a server,
    encrypted, for those who come back after the others have left. Peers
    tell the others when their room is kept (awareness: kept), who then
    read it.

    Yjs, its protocols, WebRTC and WebSocket are those of JavaScript, as are
    the share and the users (JSON). *)

(** {1 Shares and users} *)

val new_share : unit -> Jv.t
(** A new share: [{ room, key }]. *)

val share_link : Jv.t -> Jstr.t
(** The address that joins a share: the page with #join=room.key (the key
    stays in the browser: the fragment is not sent to the server). *)

val parse_join : Jv.t -> Jv.t
(** The share of the value of #join, or null. *)

val forget_share : Jv.t -> unit Fut.t
(** Forget the document of a share kept in this browser. *)

val member_id : Jv.t -> Jstr.t
(** The id of this browser in a share, its own (random, kept per room): in
    the awareness and the messages of the chat; not linked to other
    projects nor to the id of feedback (Feedback.browser_uid). *)

val get_user : unit -> Jv.t
(** The user of this browser, as other peers see them: [{ name, color }] (a
    guest with a random color the first time). *)

(** {1 Shared projects} *)

type provider
(** The connections to the peers. *)

(** A shared project (read only outside). *)
type shared = private {
  project : Project.t;
  share : Jv.t;
  is_open : Jstr.t -> bool;
  signaling_url : Jv.t;
  ice_servers : Jv.t;
  shared_on_peers : int -> unit;
  on_name : Jstr.t -> unit;
  on_bundle : Jstr.t -> unit;
  on_engine : Jstr.t -> unit;
  sdoc : Jv.t;                     (** the Y.Doc *)
  files : Jv.t;
  meta : Jv.t;
  sawareness : Jv.t;               (** the awareness of the peers *)
  undo_managers : Jv.t Js.Tbl.t;
  authors : Jv.t;
  (** The users of the clients seen since the page was opened, kept when
      they leave: client → [{ name, color }] (see authors.ml), a Map. *)
  mutable provider : provider option;
  mutable applying : bool;
  mutable persistence : Jv.t;
  mutable mailbox : Mailbox.t option;
  mutable sdestroyed : bool;
}

val create :
  Project.t -> Jv.t -> is_open:(Jstr.t -> bool) -> signaling:Jv.t -> ice_servers:Jv.t -> on_peers:(int -> unit) ->
  on_name:(Jstr.t -> unit) -> on_bundle:(Jstr.t -> unit) -> on_engine:(Jstr.t -> unit) -> mailbox:Jstr.t list ->
  on_kept:(Jv.t -> unit) -> on_away:(Jv.t list -> unit) -> shared
(** [create project share ...]: [is_open path], the file is in the editor,
    bound to its Y.Text (whose changes the editor receives itself);
    [signaling], [ice_servers]: those of config.js; [on_peers n] as peers
    come and go; [on_name], [on_bundle], [on_engine]: another peer renamed
    the project, or changed its bundle or its engine; [mailbox]: the
    addresses of the mailboxes, that of new rooms first (see mailbox.ml),
    or none; [on_kept state] when the room is kept or not; [on_away users]
    when changes of others were read there. *)

val start : shared -> seed:bool -> unit Fut.or_error
(** Load the document, then put in it the project's files if [seed] (the
    first time it is shared), else make the project like it. *)

val connect : shared -> unit
(** Connect to the peers (and start the mailbox). *)

val destroy : shared -> unit Fut.or_error
(** Disconnect (the changes the room lacks stored first). *)

val clear : shared -> unit Fut.or_error
(** Stop sharing: forget the document (the project keeps its files). *)

val text : shared -> Jstr.t -> Jv.t
(** The Y.Text of a text file, or null. *)

val undo_manager : shared -> Jstr.t -> Jv.t
(** The Y.UndoManager of a text file. *)

val peers : shared -> int
(** The number of peers connected. *)

val users : shared -> Jv.t list
(** The users here, this one first: [[{ name, color, self }]]. *)

val set_user_name : shared -> Jv.t -> unit
(** The name of the user of this browser. *)

val set_name : shared -> Jstr.t -> unit
val set_bundle : shared -> Jstr.t -> unit
val set_engine : shared -> Jstr.t -> unit
(** The name, bundle, engine of the project, for the other peers. *)

(** {1 The mailbox} *)

val can_keep : shared -> bool
(** Whether there is a mailbox. *)

val kept : shared -> Jv.t
(** The state of the room ([{ expires, size, limits, … }]), or null when
    not kept. *)

val keep : shared -> Jv.t Fut.or_error
(** Keep the changes in the room from now. *)

val stop_keeping : shared -> Jv.t Fut.or_error
(** Delete the room, for everyone. *)

(** {1 For the other modules} *)

val str : Jv.t -> Jstr.t
(** [String(x)] *)

val entries : Jv.t -> Jv.t list
(** [Array.from(iterable)] *)
