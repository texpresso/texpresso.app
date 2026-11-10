(** Beamer documents: the frames of a source, for the slides of the
    preview (app_slides.ml) and the context of the assistant. *)

(** A frame: the lines (from 1) of its [\begin{frame}] and [\end{frame}],
    and its title when the source gives one. *)
type frame = { from : int; mutable to_ : int; mutable title : Jstr.t option }

(** The text loads the beamer class. *)
val is_beamer : Jstr.t -> bool

(** The frames of the text, in order. *)
val frames : Jstr.t -> frame list
