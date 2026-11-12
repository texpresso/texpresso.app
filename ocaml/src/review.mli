(** The changes of AI assistance under review in the editor (assist,
    app_assistance). A change is made at once (the document compiles with
    it), and stays marked until the user accepts it (✓: the marks go) or
    rejects it (✕: the text before it comes back): the text inserted is
    green, the text removed shown struck out where it was. A change undone
    in the editor (undo) leaves the review. *)

(** A change, in the text of its file now: from–to the text inserted
    (offsets, moved by the edits), deleted the text it replaced *)
type hunk = {
  id : int;  (** (given by {!add}) *)
  mutable from : int;
  mutable to_ : int;
  deleted : Jstr.t;
  created : bool;  (** the file was created by the change, all of it *)
}

(** A change rejected, for the model: at line of path, deleted came back in
    place of inserted (created: the file was deleted) *)
type rejected = { path : Jstr.t; line : int; deleted : Jstr.t; inserted : Jstr.t; created : bool }

(** The changes under review (extension: the extension of CodeMirror for
    the editor's states, which shows them) *)
type t = private {
  hunks : (Jstr.t * hunk list) Dynarray.t;  (** path → hunks, in the order of the files *)
  mutable rejected : rejected list;  (** (reversed) *)
  path : unit -> Jstr.t;
  restore : Jstr.t -> int -> int -> Jstr.t -> int * Jstr.t;
  remove : Jstr.t -> unit;
  changed : unit -> unit;
  mutable extension : Cm_extension.t;
}

val create :
  decoration:Cm.Decoration.api -> view_plugin:Cm.View_plugin.api ->
  path:(unit -> Jstr.t) -> restore:(Jstr.t -> int -> int -> Jstr.t -> int * Jstr.t) ->
  remove:(Jstr.t -> unit) -> changed:(unit -> unit) -> t
(** [create ~decoration ~view_plugin ~path ~restore ~remove ~changed]:
    path (): the path of the file in the editor; [restore path from to_ text]
    puts text back in place of from–to_ and returns the line of from and the
    text that was there; [remove path] deletes a file created (its change
    undone); changed (): the changes under review changed (to show their
    count). *)

val add : t -> Jstr.t -> hunk list -> unit
(** The changes made in a file (ids given here). *)

val accept : t -> Jstr.t -> int -> unit
(** [accept t path id]: the change keeps, unmarked. *)

val reject : t -> Jstr.t -> int -> unit
(** [reject t path id]: the text before the change comes back (the file is
    deleted if created by it). *)

val accept_all : t -> unit
val reject_all : t -> unit

val pending : t -> (Jstr.t * int * int) list
(** The changes under review: path, id, from, in the order of the files. *)

val take_rejected : t -> rejected list
(** The changes rejected since last asked, in order. *)
