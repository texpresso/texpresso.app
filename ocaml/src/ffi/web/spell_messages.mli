(** The messages of the spell checker's worker (spell_worker.ml), from the
    page and back:
    [{ id, type: 'use', files }] → [{ id, missing: [file] }],
    [{ id, type: 'check', words }] → [{ id, bad: [word] }],
    [{ id, type: 'suggest', word }] → [{ id, words: [word] }]. *)

type id
(** The id of a request, given back with its answer. *)

type request =
  | Use of { id : id; files : string list }
      (** The dictionaries to check against (their names, without .aff/.dic). *)
  | Check of { id : id; words : Jstr.t list }
  | Suggest of { id : id; word : Jstr.t }
  | Other  (** Another type: no answer. *)

val on_message : (request -> unit) -> unit
(** [onmessage] of the worker: f of each request. *)

val missing : id -> string list -> unit
(** The answer to Use: the dictionaries that could not be loaded. *)

val bad : id -> Jstr.t list -> unit
(** The answer to Check: the words not right. *)

val words : id -> Jstr.t list -> unit
(** The answer to Suggest. *)

(* B2 group 3: the page's side *)

type client
(** The worker, from the page: its requests waiting for their answers. *)

val client : string -> client
(** [new Worker(url, { type: 'module' })] *)

val use : client -> Jstr.t list -> Jstr.t list Fut.t
(** [{ type: 'use', files, id }]: the dictionaries missing. *)

val check : client -> Jstr.t list -> Jstr.t list Fut.t
(** [{ type: 'check', words, id }]: the words not right. *)

val suggest : client -> Jstr.t -> Jstr.t list Fut.t
(** [{ type: 'suggest', word, id }]: the words to suggest. *)
