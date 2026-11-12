(** The data of a drag (DataTransfer) by type, what Brr's
    Ev.Data_transfer lacks. *)

val has_type : Brr.Ev.Data_transfer.t -> Jstr.t -> bool
(** [dt.types.includes(type)] *)

val get : Brr.Ev.Data_transfer.t -> Jstr.t -> Jstr.t
(** [dt.getData(type)] ("" if none) *)

val set : Brr.Ev.Data_transfer.t -> Jstr.t -> Jstr.t -> unit
(** [dt.setData(type, data)] *)
