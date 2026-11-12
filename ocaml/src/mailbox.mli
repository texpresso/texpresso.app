(** The mailbox of a shared project (deploy/MAILBOX.md), for collab.ml:
    when its room is kept, the changes are also stored on the server,
    encrypted, and those made by others while this browser was away are
    read from there.

    While others are online, they have the changes: nothing is stored. The
    browser left alone stores what the room lacks, its own changes and
    those of the others it got, as one entry: after a pause (a minute), and
    when the tab is hidden or closes, then whoever is online (everyone may
    be leaving at once; storing twice is harmless). *)

type t
(** The mailbox of a room. *)

val create :
  ?origin:Yjs_update.origin -> Jstr.t list -> room:Jstr.t -> key:Jstr.t -> Yjs_update.doc ->
  user:(unit -> Mailbox_protocol.user) -> author_of:(float -> Mailbox_protocol.user option) -> peers:(unit -> int) ->
  on_state:(Mailbox_protocol.state option -> unit) ->
  on_away:(Mailbox_protocol.user list -> (float * Mailbox_protocol.user) list -> unit) -> t
(** [create urls ~room ~key doc ~user ~author_of ~peers ~on_state ~on_away]:
    the mailbox of the room of a share (room, key: those of its link, see
    collab.ml), for the Yjs document [doc]; [origin]: that of the
    transactions of the updates it reads (a new one by default).

    [urls]: the mailboxes, the one of new rooms first, then those draining
    (moved from: their rooms are still used until they expire). The room is
    looked for in each, in order; only when none has it is it made in the
    first.

    [user ()]: who stores; [author_of client]: the user of a Yjs client, if
    known (sent for authorship); [peers ()]: how many others are online;
    [on_state state] when the room is made, read, full (Mailbox_protocol.full)
    or gone (None); [on_away users authors] when changes of others were
    read: their users, and the users of Yjs clients. *)

val start : t -> unit Fut.or_error
(** Read the room, then keep up with it. *)

val state : t -> Mailbox_protocol.state option
(** The room, if any. *)

val keep : t -> unit Fut.or_error
(** Make the room: the changes are kept from now. *)

val stop : t -> unit Fut.or_error
(** Delete the room, for everyone. *)

val refresh : t -> unit Fut.or_error
(** Read the room, then the entries not read, then store what it lacks
    from here. *)

val alone : t -> unit
(** The others left: store after a pause. *)

val flush : ?alone:bool -> ?closing:bool -> t -> unit Fut.or_error
(** Store what the room lacks now: [alone], only if nobody else is online
    (they have the changes); [closing], whoever is. *)

val forget : t -> unit
(** Forget what this browser knows of the room. *)

val destroy : t -> unit
(** Stop listening and polling. *)

val unbase64url : Jstr.t -> Brr.Tarray.uint8
(** The bytes of base64url text (raises an exception of JavaScript when it
    is not). *)

val api : t Mailbox_protocol.api
(** The same, for JavaScript ([Mailbox_protocol.export]: the tests of the
    mailbox, through app/ui/mailbox.js). *)
