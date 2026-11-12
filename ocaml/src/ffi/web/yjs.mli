(** Yjs (shared documents), its protocols (y-protocols: sync, awareness),
    the binary encoding of lib0 they use, and y-indexeddb (a document kept
    in IndexedDB), as the bundle of vendor/codemirror exports them (Y,
    syncProtocol, awarenessProtocol, encoding, decoding,
    IndexeddbPersistence: see {!Cm.get}). For the shared projects
    (collab.ml).

    The types of JavaScript the modules not yet typed still handle have
    their [to_jv] (and [of_jv]). *)

open Brr

type client = float
(** The id of a client (a document in a page): a number of JavaScript (a
    uint32, which an int of OCaml does not hold). *)

type origin
(** What made a change: given to the change, given back with the updates
    and the changes of the awareness it makes. *)

type doc
(** A Y.Doc. *)

type map
(** A Y.Map of a document. *)

type text
(** A Y.Text. *)

type listener
(** A function of JavaScript listening to events (to remove it). *)

(** Origins. *)
module Origin : sig
  val make : tag:string -> id:Jstr.t -> origin
  (** A new origin, [{ [tag]: true, id }]. *)

  val has_tag : origin -> string -> bool
  (** Whether the origin is an object with the property [tag] true(thy). *)

  val of_string : string -> origin
  (** An origin that is a string. *)

  val to_jv : origin -> Jv.t
  val of_jv : Jv.t -> origin
end

(** Documents. *)
module Doc : sig
  type t = doc

  val create : unit -> t
  (** [new Y.Doc()] *)

  val client_id : t -> client
  (** Its clientID: the client of the changes made here. *)

  val as_client : t -> client -> (unit -> unit) -> unit
  (** [as_client doc client f]: [f ()] with the changes made as [client],
      then the clientID it had again. *)

  val transact : t -> (unit -> unit) -> unit
  (** [doc.transact(f)]: the changes of [f], as one. *)

  val get_map : t -> string -> map
  (** [doc.getMap(name)] *)

  val on_update : t -> (Tarray.uint8 -> origin -> unit) -> listener
  (** [doc.on('update', f)]: [f update origin] after each change. *)

  val off_update : t -> listener -> unit

  val destroy : t -> unit

  val to_jv : t -> Jv.t
  val of_jv : Jv.t -> t
end

(** Texts. *)
module Text : sig
  type t = text

  val create : Jstr.t -> t
  (** [new Y.Text(s)] *)

  val to_jstr : t -> Jstr.t
  (** [text.toString()] *)

  val length : t -> int
  (** In UTF-16 units. *)

  val doc : t -> doc
  (** The document it is in. *)

  val insert : t -> int -> Jstr.t -> unit
  val delete : t -> int -> int -> unit
  (** [delete text at length] *)

  val fold_items : (client -> int -> 'a -> 'a) -> t -> 'a -> 'a
  (** [fold_items f text acc]: [f client length acc] for each item of the
      text in order (the characters inserted together by one client), but
      those deleted or not counted. *)

  val to_jv : t -> Jv.t
  val of_jv : Jv.t -> t
end

(** Maps. *)
module Map : sig
  type t = map

  (** A value of a map of files. *)
  type file =
    | Absent
    | Text of text
    | Bytes of Tarray.uint8  (** a Uint8Array *)
    | Other of Tarray.uint8  (** another value, as it is *)

  val file : t -> Jstr.t -> file
  (** [map.get(key)], the value of a map of files. *)

  val set_text : t -> Jstr.t -> text -> unit
  val set_bytes : t -> Jstr.t -> Tarray.uint8 -> unit

  val files : t -> (Jstr.t * file) list
  (** The entries of a map of files, in order. *)

  (** A value of a map of strings. *)
  type string_value =
    | Undefined  (** absent *)
    | Null
    | String of Jstr.t  (** [String(value)] *)

  val string : t -> string -> string_value
  val set_string : t -> string -> Jstr.t option -> unit
  (** None: null. *)

  val has : t -> Jstr.t -> bool
  val delete : t -> Jstr.t -> unit

  (** A change of an observed map or of what is in it. *)
  module Event : sig
    type t

    val target_is : t -> map -> bool
    (** Whether it is a change of this map. *)

    val keys : t -> Jstr.t list
    (** The keys of the map changed. *)

    val path_key : t -> Jstr.t option
    (** The key of the value of the map changed (a change of what is in it),
        if a string. *)
  end

  val observe_deep : t -> (Event.t list -> local:bool -> unit) -> unit
  (** [map.observeDeep(f)]: [f events ~local] for the changes of a
      transaction to the map and what is in it; [local], made here. *)

  val observe : t -> (local:bool -> unit) -> unit
  (** [map.observe(f)]: the changes of the map. *)
end

(** Undo histories of texts (Y.UndoManager). *)
module Undo_manager : sig
  type t

  val create : text -> t
  val is_of : t -> text -> bool
  (** Whether it is the history of this text. *)

  val destroy : t -> unit
  val to_jv : t -> Jv.t
end

(** The awareness of a document (y-protocols): the state of each client
    (its user, its cursor...), shared but not stored. *)
module Awareness : sig
  type t
  type state
  (** The state of a client: an object of JavaScript. *)

  val create : doc -> t
  (** [new awarenessProtocol.Awareness(doc)] *)

  val states : t -> (client * state) list
  (** The states of the clients, in order. *)

  val clients : t -> client list
  (** The clients that have a state. *)

  val field : state -> string -> Jv.t
  (** A field of a state. *)

  val set_local_field : t -> string -> Jv.t -> unit
  (** [awareness.setLocalStateField(k, v)] *)

  val on_change : t -> (unit -> unit) -> listener
  (** [awareness.on('change', f)]: states added, removed, or changed. *)

  val off_change : t -> listener -> unit

  val on_update : t -> (client list -> origin -> unit) -> listener
  (** [awareness.on('update', f)]: [f clients origin], the clients added,
      updated (even the same) and removed. *)

  val off_update : t -> listener -> unit

  val to_jv : t -> Jv.t
end

(** {1 Protocols} *)

(** Encoders of lib0. *)
module Encoder : sig
  type t

  val create : unit -> t
  val write_var_uint : t -> int -> unit
  val write_var_uint8_array : t -> Tarray.uint8 -> unit
  val length : t -> int
  val to_uint8 : t -> Tarray.uint8
end

(** Decoders of lib0. *)
module Decoder : sig
  type t

  val create : Tarray.uint8 -> t
  val read_var_uint : t -> float
  val read_var_uint8_array : t -> Tarray.uint8
  val read_var_string : t -> Jstr.t
end

(** The sync protocol: messages that make two documents the same. *)
module Sync_protocol : sig
  val write_sync_step1 : Encoder.t -> doc -> unit
  (** The state of a document, which the other answers with what it lacks. *)

  val read_sync_message : Decoder.t -> Encoder.t -> doc -> origin -> unit
  (** Read a message into the document, the answer (if any) to the
      encoder. *)

  val write_update : Encoder.t -> Tarray.uint8 -> unit
end

(** The awareness protocol. *)
module Awareness_protocol : sig
  val encode_update : Awareness.t -> client list -> Tarray.uint8
  (** The states of these clients. *)

  val apply_update : Awareness.t -> Tarray.uint8 -> origin -> unit

  val remove_states : Awareness.t -> client list -> origin -> unit
end

(** {1 Storage} *)

(** A document kept in IndexedDB (y-indexeddb). *)
module Persistence : sig
  type t

  val create : Jstr.t -> doc -> t
  (** [new IndexeddbPersistence(name, doc)]: the database [name] loaded
      into the document, then kept like it. *)

  val when_synced : t -> unit Fut.or_error
  (** Once loaded. *)

  val destroy : t -> unit Fut.or_error
  (** Stop (what is stored stays). *)

  val clear_data : t -> unit Fut.or_error
  (** Stop and delete the database. *)

  val delete_database : Jstr.t -> unit Fut.t
  (** [indexedDB.deleteDatabase(name)]: done when it succeeds, fails or is
      blocked. *)
end

(* B2 group 4: the chat (app_chat.ml): its messages, places in texts *)

(** Arrays (Y.Array) of values of JSON. *)
module Json_array : sig
  type t
  type observer

  val get : doc -> string -> t
  (** [doc.getArray(name)] *)

  val to_list : t -> Json_value.t list
  (** [array.toArray()] *)

  val length : t -> int

  val push : t -> Json_value.t list -> unit
  (** At the end. *)

  val delete : t -> int -> int -> unit
  (** [delete a at length] *)

  val observe : t -> (local:bool -> added:(unit -> Json_value.t list) -> unit) -> observer
  (** [array.observe(f)]: [f ~local ~added] at each change; [local], made
      here; [added ()], the values added. *)

  val unobserve : t -> observer -> unit
end

(** Relative positions: a place in a text that follows its changes, as
    JSON. *)
module Relative_position : sig
  val of_index : text -> int -> assoc:int -> Json_value.t
  (** [relativePositionToJSON(createRelativePositionFromTypeIndex(text,
      index, assoc))] (assoc: 0, after; -1, before). *)

  val index : doc -> Json_value.t -> int option
  (** Where it is now in the document
      ([createAbsolutePositionFromRelativePosition(createRelativePositionFromJSON(json),
      doc).index]), if it still is. *)
end
