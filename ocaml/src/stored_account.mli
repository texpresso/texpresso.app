(** The account of a service in this browser (Dropbox, GitHub): kept in the
    state store of the projects (Project.state), cached once loaded. *)

module Make (A : sig
    type t
    val key : string  (* its key in the state store *)
    val decode : Idb.value -> t option
    val encode : t -> Idb.value
  end) : sig
  val load : unit -> A.t option Fut.or_error
  (** The account, None if there is none *)

  val save : A.t option -> unit Fut.or_error
  (** Kept (None: forgotten) *)

  val cached : unit -> A.t option option
  (** As loaded (None: not yet) *)

  val connected : unit -> bool Fut.or_error
end
