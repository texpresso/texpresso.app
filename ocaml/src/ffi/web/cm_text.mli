(** What the overlay of the edits (overlay.ml) uses of CodeMirror's texts
    and change sets beyond {!Cm}: their contents, and the change sets
    composed and inverted. *)

val to_string : Cm.Text.t -> Jstr.t
(** [text.toString()] *)

val slice_string : Cm.Text.t -> int -> int -> Jstr.t
(** [text.sliceString(from, to)] (UTF-16 units) *)

val compose : Cm.Changes.t -> Cm.Changes.t -> Cm.Changes.t
(** [a.compose(b)]: a then b. *)

val invert : Cm.Changes.t -> Cm.Text.t -> Cm.Changes.t
(** [changes.invert(doc)]: the changes back to doc, the text they apply
    to. *)

val length : Cm.Changes.t -> int
(** [changes.length]: the length of the text they apply to. *)
