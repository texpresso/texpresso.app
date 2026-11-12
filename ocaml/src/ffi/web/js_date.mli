(** Date: the time, and dates as the language of the browser writes them. *)

val now : unit -> float
(** [Date.now()]: milliseconds since the epoch. *)

(** The date and time of the clock, local. *)
type local_time = { year : int; month : int; (** from 0 *) day : int; hours : int; minutes : int; seconds : int }

val local_time : unit -> local_time
(** Of [new Date()]. *)

val time : float -> Jstr.t
(** The hour and minute of a time ([toLocaleTimeString], 2-digit). *)

val day : float -> Jstr.t
(** The day of a time ([toLocaleDateString]: short weekday, day, short
    month). *)

(* B2 group 4: the chat *)

val date : float -> Jstr.t
(** The date of a time as the browser writes it by default
    ([toLocaleDateString()]). *)
