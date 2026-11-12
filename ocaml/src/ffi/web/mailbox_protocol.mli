(** The mailbox of shared projects (deploy/MAILBOX.md; mailbox.ml): its
    requests and answers, the header of its entries, what this browser
    keeps of a room (localStorage, JSON), and the Mailbox as JavaScript
    sees it (the tests of the mailbox). *)

(** {1 Users} *)

(** Who changed the project. *)
type user = { name : Jstr.t; color : Jstr.t }

val user_of_jv : Jv.t -> user
(** [{ name, color }] (missing: ""). *)

val user_to_jv : user -> Jv.t

(** {1 Rooms} *)

type state
(** A room, as the server says: [{ created, last, snapshot, entries, size,
    expires, limits }], and [full] once a write was refused for its size. *)

val created : state -> Jstr.t option
(** When the room was made (a room made again is another), if said. *)

val last : state -> float option
(** The number of the last entry. *)

val entries : state -> float
(** The entries stored (NaN when not said). *)

val full : state -> bool

val with_full : state option -> state
(** The room, full ([{ ...state, full: true }]). *)

val state_to_jv : state -> Jv.t

(** {1 Requests} *)

type reply
(** An answer: its status (0: no network) and its body, JSON or bytes. *)

val request :
  url:Jstr.t -> token:Jstr.t -> ?body:Brr.Tarray.uint8 -> keepalive:bool -> string -> reply Fut.t
(** [request ~url ~token ~body ~keepalive meth], never an error (no
    network: status 0). *)

val no_reply : int -> reply
(** An answer of this status, without a body. *)

val status : reply -> int

val state : reply -> state
(** The body, as a room (with [seq], for an entry stored: see
    {!stored}). *)

val stored : reply -> float option * state
(** The answer to an entry stored: its number, and the room. *)

val log : reply -> Brr.Tarray.uint8
(** The body, as bytes (entries: u32 number, u32 length, the entry). *)

val error : reply -> Jstr.t option
(** The error said by the server. *)

(** {1 Entries} *)

(** The header of an entry: who stored it, and the users of the Yjs clients
    of its update (None: not said). Users without a name are left out. *)
type header = { by : user option; authors : (float * user) list option }

val header_to_json : user -> (float * user) list -> Jstr.t
val header_of_json : Jstr.t -> header
(** Raises (an exception of JavaScript) when not JSON. *)

(** {1 What this browser keeps of a room} *)

type local = {
  mutable seen : float;  (** the number of the last entry read *)
  mutable made : Jstr.t option;  (** when the room read was made *)
  sv : float Js.Tbl.t;
  (** what the room has as far as known: client (as a string) → clock *)
  mutable ds : Jstr.t;  (** a hash of the deletions of the project the room has *)
}

val fresh_local : unit -> local
val load_local : string -> local
(** Kept under the key, or fresh. *)

val save_local : string -> local -> unit
val remove_local : string -> unit

(** {1 For JavaScript} *)

(** What a mailbox does, for {!export}. *)
type 'm api = {
  create :
    Jstr.t list -> room:Jstr.t -> key:Jstr.t -> Yjs_update.doc -> origin:Yjs_update.origin ->
    user:(unit -> user) -> author_of:(float -> user option) -> peers:(unit -> int) ->
    on_state:(state option -> unit) -> on_away:(user list -> (float * user) list -> unit) -> 'm;
  start : 'm -> unit Fut.or_error;
  destroy : 'm -> unit;
  alone : 'm -> unit;
  refresh : 'm -> unit Fut.or_error;
  keep : 'm -> unit Fut.or_error;
  stop : 'm -> unit Fut.or_error;
  forget : 'm -> unit;
  flush : alone:bool -> closing:bool -> 'm -> unit Fut.or_error;
  get_state : 'm -> state option;
  url : 'm -> Jstr.t;
  get_local : 'm -> local;
}

val export : 'm api -> Exports.t
(** [{ Mailbox(urls, share, doc, { user, authorOf, peers, onState, onAway }) }]:
    the object made is the origin of the transactions of the updates read. *)

(* B2 group 4: sharing *)

val expires : state -> float
(** When the room expires (the time of [new Date(state.expires)]: NaN
    when not said). *)
