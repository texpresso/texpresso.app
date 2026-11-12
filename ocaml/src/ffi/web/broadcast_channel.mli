(** Messages between the tabs of the site (BroadcastChannel). *)

type t

val create : string -> t option
(** [new BroadcastChannel(name)], None when the browser has none. *)

val post : t -> Json_value.t -> unit
(** [channel.postMessage(data)] *)

val on_message : t -> (Json_value.t -> unit) -> unit
(** [f data] for each message of another tab, for good. *)
