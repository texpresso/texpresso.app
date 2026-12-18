(** config.js (which a deployment replaces, and which stays JavaScript): its
    exports, given once by index.html (texpresso_ocaml.config(config)), as
    OCaml values. Each getter reads the export when called (after {!set}
    ran). *)

val set : Exports.t
(** The function of JavaScript that sets config.js. *)

(** {1 Bundles and engines} *)

val bundles : unit -> Engine_messages.bundle list
(** BUNDLES, in their order. *)

val bundle : Jstr.t -> Engine_messages.bundle option
(** [BUNDLES.get(name)] *)

val default_bundle : unit -> Jstr.t
(** DEFAULT_BUNDLE *)

val engines : unit -> (Jstr.t * Jstr.t) list
(** ENGINES: name, title, in their order. *)

val engine_title : Jstr.t -> Jstr.t option
(** [ENGINES.get(name)] *)

val default_engine : unit -> Jstr.t
(** DEFAULT_ENGINE *)

(** {1 Services} *)

val signaling_url : unit -> Jstr.t option
(** SIGNALING_URL, as text; [None] when the deployment has no shared
    projects. *)

val ice_servers : unit -> Webrtc.Ice_servers.t
(** ICE_SERVERS *)

val mailbox_urls : unit -> Jstr.t list
(** MAILBOX_URLS, as text ([] when undefined). *)

val feedback_url : unit -> Jstr.t option
(** FEEDBACK_URL, None when null (or empty). *)

val crash_url : unit -> Jstr.t option
(** CRASH_URL, None when null (or empty). *)

(** DROPBOX: the app key and the endpoints given (the others: Dropbox's),
    as text. *)
type dropbox = {
  app_key : Jstr.t option;
  api : Jstr.t option;
  content : Jstr.t option;
  notify : Jstr.t option;
  authorize : Jstr.t option;
}

val dropbox : unit -> dropbox option
(** None when null or missing. *)

val github : unit -> Jstr.t option
(** GITHUB, the address of the API: None when null (no GitHub), GitHub's
    when missing (a config.js older or written by hand). *)

val channel : unit -> (Jstr.t * Jstr.t) option
(** CHANNEL: the label of the deployment and what it says on hover; None
    when null or missing. *)

val debug : unit -> bool
(** DEBUG: details for debugging shown (a local or test deployment). *)

val version : unit -> Jstr.t
(** [String(VERSION)] *)

val has_version : unit -> bool
(** Whether VERSION is given (truthy). *)
