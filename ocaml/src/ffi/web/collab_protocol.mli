(** The data of the shared projects (collab.ml) as JavaScript has it,
    decoded and encoded here: the share (stored with the project, in the
    link), the users (stored in the browser, in the awareness of the
    peers), the messages of the signalling server, the room of the
    mailbox. *)

open Brr

(** A share: the room of the project and the key of its messages. *)
module Share : sig
  type t = { room : Jstr.t; key : Jstr.t }

  val to_jv : t -> Jv.t
  (** [{ room, key }] *)

  val of_jv : Jv.t -> t option
  (** None when not truthy. *)
end

(** A user as the peers see them: [{ name, color }], and in the awareness
    [{ name, color, colorLight, uid }] (what other versions put there kept
    as it is). *)
module User : sig
  type t

  val v : name:Jstr.t -> color:Jstr.t -> t
  (** [{ name, color }] *)

  val name : t -> Jstr.t
  val color : t -> Jstr.t
  (** [String(user.name)], [String(user.color)] *)

  val basic : t -> t
  (** [{ name, color }] of the user (only). *)

  val with_name : t -> Jstr.t -> t
  (** [{ ...user, name }] *)

  val with_self : t -> bool -> t
  (** [{ ...user, self }]: the user of this browser. *)

  val load : string -> t option
  (** The user stored under a key of localStorage, if there is one with a
      name and a color. *)

  val save : string -> t -> unit
  (** (nothing when storage is blocked) *)

  val state : t -> uid:Jstr.t -> t
  (** [{ name, color, colorLight, uid }], for the awareness: colorLight, the
      color with a low alpha. *)

  val local : Yjs.Awareness.t -> t -> unit
  (** The user of the local state of the awareness. *)

  val of_state : Yjs.Awareness.state -> t option
  (** The user of a state, if any. *)

  val to_jv : t -> Jv.t
  val of_jv : Jv.t -> t
end

(** Whether the room of a client is kept (awareness: kept). *)
module Kept : sig
  val local : Yjs.Awareness.t -> bool -> unit
  val of_state : Yjs.Awareness.state -> bool
end

(** The users of the clients (client → user): a Map. *)
module Client_users : sig
  type t

  val create : unit -> t
  val size : t -> int
  val find : t -> Yjs.client -> User.t option
  val replace : t -> Yjs.client -> User.t -> unit

  val add_all : t -> t -> unit
  (** [add_all t from]: those of [from] in [t]. *)

  val of_jv : Jv.t -> t
end

(** The room of a mailbox, when kept ([{ expires, size, limits, full… }]). *)
module Room : sig
  type t = Mailbox_protocol.state

  val to_jv : t -> Jv.t

  val missing : string -> 'a
  (** Raise the TypeError of reading the property [k] of null (no mailbox). *)
end

(** The messages of the signalling server: a peer comes (hello), says it is
    here (to one, or to all), passes a description or a candidate to
    another (signal), or leaves (bye). *)
module Signal : sig
  type kind =
    | Hello
    | Here
    | Signal of { sdp : Webrtc.Description.t option; candidate : Webrtc.Candidate.t option }
    | Bye
    | Other  (** another type *)

  type t = { kind : kind; from : Jstr.t option; to_ : Jstr.t option }
  (** [from], [to_]: when truthy, as strings. *)

  val encode : t -> Tarray.uint8
  (** As JSON, in UTF-8. *)

  val decode : Tarray.uint8 -> t
  (** @raise Jv.Error when not JSON (or a signal without data). *)
end

val random_uuid : unit -> Jstr.t
(** [crypto.randomUUID()] *)

val math_random : unit -> float
(** [Math.random()] *)

(* B2 group 4: sharing, the chat *)

val user_self : User.t -> bool
(** [!!user.self]: the user of this browser (see {!User.with_self}). *)

val user_uid : User.t -> Jstr.t option
(** [user.uid], when truthy: the id of the user in the project (see
    {!User.state}). *)

val share_of_value : Idb.value option -> Share.t option
(** The share as the project stores it ({!Share.of_jv}). *)

val share_to_value : Share.t -> Idb.value
(** [{ room, key }], to store. *)
