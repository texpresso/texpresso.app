(** Times relative to now, in the language of the browser
    (Intl.RelativeTimeFormat). *)

type t

val create : ?numeric:string -> unit -> t
(** [new Intl.RelativeTimeFormat(undefined, { numeric })] ("always" by
    default, "auto": "yesterday" rather than "1 day ago"). *)

val format : t -> float -> string -> Jstr.t
(** [format(value, unit)]: unit "year", "month", "week", "day", "hour",
    "minute", "second"; negative values in the past. *)
