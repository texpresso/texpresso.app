(** The locks of the browser (navigator.locks, Web Locks API): a name held
    by one tab at a time, of all the tabs of the site. *)

val supported : unit -> bool
(** Whether the browser has them (navigator.locks). *)

type mode =
  | Wait          (** until the lock is free *)
  | If_available  (** only if it is free now ({ ifAvailable: true }) *)
  | Steal         (** taken from the tab that holds it ({ steal: true }) *)

val hold : Jstr.t -> mode -> granted:((unit -> unit) option -> unit) -> lost:(unit -> unit) -> unit
(** [hold name mode ~granted ~lost]: [granted (Some release)] once the
    lock is held, until [release ()]; [granted None] when not available
    (If_available). [lost ()] when the request fails or the lock is stolen
    by another tab. *)
