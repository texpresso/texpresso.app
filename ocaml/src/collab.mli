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

    Yjs and its protocols: yjs.ml; WebRTC: webrtc.ml; the share, the users
    and the messages of the signalling server: collab_protocol.ml. *)

(** {1 Shares and users} *)

val new_share : unit -> Collab_protocol.Share.t
(** A new share. *)

val share_link : Collab_protocol.Share.t -> Jstr.t
(** The address that joins a share: the page with #join=room.key (the key
    stays in the browser: the fragment is not sent to the server). *)

val parse_join : Jstr.t -> Collab_protocol.Share.t option
(** The share of the value of #join, if it is one. *)

val forget_share : Collab_protocol.Share.t -> unit Fut.t
(** Forget the document of a share kept in this browser. *)

val member_id : Collab_protocol.Share.t -> Jstr.t
(** The id of this browser in a share, its own (random, kept per room): in
    the awareness and the messages of the chat; not linked to other
    projects nor to the id of feedback (Feedback.browser_uid). *)

val get_user : unit -> Collab_protocol.User.t
(** The user of this browser, as other peers see them: [{ name, color }] (a
    guest with a random color the first time). *)

(** {1 Shared projects} *)

type provider
(** The connections to the peers. *)

(** A shared project (read only outside). *)
type shared = private {
  project : Project.t;
  share : Collab_protocol.Share.t;
  is_open : Jstr.t -> bool;
  signaling_url : Jstr.t;
  ice_servers : Webrtc.Ice_servers.t;
  shared_on_peers : int -> unit;
  on_name : Jstr.t -> unit;
  on_bundle : Jstr.t -> unit;
  on_engine : Jstr.t -> unit;
  sdoc : Yjs.doc;
  files : Yjs.map;
  meta : Yjs.map;
  sawareness : Yjs.Awareness.t;    (** the awareness of the peers *)
  undo_managers : Yjs.Undo_manager.t Js.Tbl.t;
  authors : Collab_protocol.Client_users.t;
  (** The users of the clients seen since the page was opened, kept when
      they leave (see authors.ml). *)
  mutable provider : provider option;
  mutable applying : bool;
  persistence : Yjs.Persistence.t;
  mutable mailbox : Mailbox.t option;
  mutable sdestroyed : bool;
}

val create :
  Project.t -> Collab_protocol.Share.t -> is_open:(Jstr.t -> bool) -> signaling:Jstr.t ->
  ice_servers:Webrtc.Ice_servers.t -> on_peers:(int -> unit) -> on_name:(Jstr.t -> unit) ->
  on_bundle:(Jstr.t -> unit) -> on_engine:(Jstr.t -> unit) -> mailbox:Jstr.t list ->
  on_kept:(Collab_protocol.Room.t option -> unit) -> on_away:(Collab_protocol.User.t list -> unit) -> shared
(** [create project share ...]: [is_open path], the file is in the editor,
    bound to its Y.Text (whose changes the editor receives itself);
    [signaling], [ice_servers]: those of config.js; [on_peers n] as peers
    come and go; [on_name], [on_bundle], [on_engine]: another peer renamed
    the project, or changed its bundle or its engine; [mailbox]: the
    addresses of the mailboxes, that of new rooms first (see mailbox.ml),
    or none; [on_kept room] when the room is kept or not; [on_away users]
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

val text : shared -> Jstr.t -> Yjs.text option
(** The Y.Text of a text file. *)

val undo_manager : shared -> Jstr.t -> Yjs.Undo_manager.t
(** The Y.UndoManager of a text file. *)

val peers : shared -> int
(** The number of peers connected. *)

val users : shared -> Collab_protocol.User.t list
(** The users here, this one first: [[{ name, color, self }]]. *)

val set_user_name : shared -> Jstr.t -> unit
(** The name of the user of this browser. *)

val set_name : shared -> Jstr.t -> unit
val set_bundle : shared -> Jstr.t -> unit
val set_engine : shared -> Jstr.t -> unit
(** The name, bundle, engine of the project, for the other peers. *)

(** {1 The mailbox} *)

val can_keep : shared -> bool
(** Whether there is a mailbox. *)

val kept : shared -> Collab_protocol.Room.t option
(** The room, when kept. *)

val keep : shared -> unit Fut.or_error
(** Keep the changes in the room from now. *)

val stop_keeping : shared -> unit Fut.or_error
(** Delete the room, for everyone. *)
