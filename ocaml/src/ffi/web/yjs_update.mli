(** Yjs (the export Y of the bundle of vendor/codemirror): a document seen
    as its updates and state vectors, for the mailbox. The clients of a
    document are numbers (uint32: floats); a state vector says, of each
    client, the clock of its changes that a document has. *)

type doc
(** A [Y.Doc]. *)

val doc_of_jv : Jv.t -> doc

val client_id : doc -> float
(** [doc.clientID] *)

val encode_state_vector : doc -> Brr.Tarray.uint8
(** [Y.encodeStateVector(doc)] *)

val decode_state_vector : Brr.Tarray.uint8 -> (float * float) list
(** [Y.decodeStateVector(sv)]: client, clock. *)

val encode_state_as_update : ?sv:Brr.Tarray.uint8 -> doc -> Brr.Tarray.uint8
(** [Y.encodeStateAsUpdate(doc, sv)]: what the document has beyond [sv]
    (all of it by default). *)

val update_meta : Brr.Tarray.uint8 -> (float * float * float) list
(** [Y.parseUpdateMeta(update)]: client, the clock its changes in the
    update start from, the clock they end at (in the order of [to]). *)

type origin
(** The origin of a transaction (any value). *)

val origin : unit -> origin
(** A new origin (an object, [===] only to itself). *)

val same_origin : origin -> origin -> bool
(** [===] *)

val apply_update : doc -> Brr.Tarray.uint8 -> origin -> unit
(** [Y.applyUpdate(doc, update, origin)] *)

type listener

val on_update : doc -> (origin -> unit) -> listener
(** [doc.on('update', (update, origin) => f(origin))] *)

val off_update : doc -> listener -> unit
(** [doc.off('update', ...)] *)

val origin_of_jv : Jv.t -> origin
