(** Papers of arXiv opened as new projects, from their sources: by their
    identifier or link, asked, or in the address (#arxiv=ID). *)

val id_of : Jstr.t -> Jstr.t option
(** The identifier of a paper in a text: alone (2401.12345v2,
    hep-th/9901001, after arXiv:), or in a link of arXiv. *)

val ask : unit -> unit
(** Asks for a paper, opens it as a new project *)

val setup : unit -> unit
(** The button of the dialog of the projects; the paper of the address,
    now and when it changes *)
