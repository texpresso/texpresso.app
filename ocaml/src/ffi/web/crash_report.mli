(** Crash reports (crashes.ml): what this browser keeps of those it sent
    (localStorage, JSON), and the report as sent to the crash url (JSON,
    saved by cloudflare/crashes.js). *)

(** A crash sent: when, and how many times it happened since. *)
type sent = { at : float; repeats : float }

val load_sent : string -> (Jstr.t * sent) list
(** The crashes sent, by signature, as kept under a key (none when missing
    or unreadable). *)

val save_sent : string -> (Jstr.t * sent) list -> unit
(** Kept under the key (nothing when storage is blocked). *)

type report = {
  kind : string;  (** "page", "engine", "load"... *)
  message : Jstr.t;
  stack : Jstr.t;
  repeats : float;
  uid : Jstr.t;  (** of this browser *)
  version : string;  (** of the app *)
  bundle : Jstr.t;
}

val send : url:string -> report -> unit
(** POSTs the report, with the browser's user agent, as JSON (keepalive);
    failures ignored. *)
