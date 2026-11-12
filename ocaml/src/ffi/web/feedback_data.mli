(** The feedback chat (feedback.ml): what this browser keeps (localStorage,
    JSON) and the messages as sent to the feedback url (JSON, saved by
    cloudflare/feedback.js). *)

val browser_uid : string -> Jstr.t
(** The random id of this browser, kept under the key (made the first
    time); for this page only when storage is blocked. *)

(** Where answers go, as given (both optional). *)
type contact = { name : Jstr.t option; email : Jstr.t option }

val load_contact : string -> contact
val save_contact : string -> contact -> unit

val load_log : string -> (Jstr.t * float) list
(** The messages sent from this browser: text, time. *)

val save_log : string -> (Jstr.t * float) list -> unit

(** The place of the panel: the corner it keeps to (x: "left" or "right",
    y: "top" or "bottom") and the distances to it, a size per tab (px). *)
type corner = { x : string; y : string; dx : float; dy : float }
type size = { w : float; h : float }
type geometry = { corner : corner option; sizes : (string * size) list }

val load_geometry : string -> geometry
val save_geometry : string -> geometry -> unit

(** A message sent. *)
type message = {
  message : Jstr.t;  (** "" with a contact alone *)
  contact : contact;
  uid : Jstr.t;
  version : string;
  bundle : Jstr.t;
  website : Jstr.t;  (** the field of the trap for robots *)
}

(** The answer: sent, or why not. *)
type reply = { ok : bool; error : Jstr.t option }

val post : url:string -> message -> reply Fut.t
(** POSTs the message as JSON (a failure of the network: not ok, "Not
    sent: check the connection."; an answer not JSON: "HTTP status"). *)
