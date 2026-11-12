(** What the editor asks of the engine's worker (worker.ml; the messages
    as it decodes them: {!Engine_messages.message}): the patches of the
    texts, the cursor, the questions. *)

val patch : Brr_webworkers.Worker.t -> path:Jstr.t -> version:int -> (int * int * Brr.Tarray.uint8) list -> unit
(** [{ cmd: 'patch', path, edits: [[from, to, bytes]...], version }], the
    buffers of the bytes transferred. *)

val cursor : Brr_webworkers.Worker.t -> path:Jstr.t -> offset:int -> unit
(** [{ cmd: 'cursor', path, offset }] *)

val query : Brr_webworkers.Worker.t -> qid:int -> Json_value.t -> unit
(** [{ cmd: 'query', qid, ...question }] *)
