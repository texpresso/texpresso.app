(** The address of the page: its hash set, replaced in the history, and
    the parameters there changed in place (URLSearchParams, which Brr
    reads only). *)

val set_hash : Jstr.t -> unit
(** [location.hash = h] (a hashchange follows when it changed). *)

val replace : Jstr.t -> unit
(** [history.replaceState(null, "", url)]: the address changed, no
    hashchange, no entry in the history. *)

val params_set : Brr.Uri.Params.t -> string -> Jstr.t -> unit
(** [params.set(k, v)] *)

val params_delete : Brr.Uri.Params.t -> string -> unit
(** [params.delete(k)] *)
