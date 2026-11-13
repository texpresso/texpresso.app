(** The feedback chat, a tab of the panel (panel.ml; set up by
    app_assistance): people write as in a messenger, a few words at a
    time. Each message goes to the feedback url (config.js; saved by
    cloudflare/feedback.js) with the version of the app, the bundle of the
    project and a random id of this browser (uid), never the document. A
    name and an e-mail are asked after the first message, optional: sent
    alone, they belong to the messages of the same uid. *)

val setup_feedback :
  Brr.El.t -> url:string -> version:string -> bundle:(unit -> Jstr.t) -> crashes:bool ->
  settings:(unit -> unit) option -> unit
(** [setup_feedback pane ~url ~version ~bundle ~crashes ~settings]: the
    chat in its pane. bundle () → its name; crashes: crash reports are on
    (said below the greeting, with settings () opening the settings to turn
    them off). *)

val browser_uid : unit -> Jstr.t
(** The random id of this browser (kept in localStorage; for this page only
    when storage is blocked), also sent with crash reports. *)
