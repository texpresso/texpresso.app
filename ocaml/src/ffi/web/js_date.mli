(** Date: the time, and dates as the language of the browser writes them. *)

val now : unit -> float
(** [Date.now()]: milliseconds since the epoch. *)

val time : float -> Jstr.t
(** The hour and minute of a time ([toLocaleTimeString], 2-digit). *)

val day : float -> Jstr.t
(** The day of a time ([toLocaleDateString]: short weekday, day, short
    month). *)
