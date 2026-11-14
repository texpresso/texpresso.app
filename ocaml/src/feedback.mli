(** The feedback chat, a tab of the panel (panel.ml; set up by
    app_assistance): people write as in a messenger, a few words at a
    time. Each message goes to the feedback url (config.js; saved by
    cloudflare/feedback.js) with the version of the app, the bundle of the
    project and a random id of this browser (uid), never the document. A
    name and an e-mail are asked after the first message, optional: sent
    alone, they belong to the messages of the same uid. Our answers come
    back by the uid, and the news of each version (news.json), as messages
    of ours. *)

(** What we send to the chat (the news, our answers), not read yet: their
    number, and marked read when the chat is in sight. *)
type t = { unread : unit -> int; mark_read : unit -> unit }

val setup_feedback :
  Brr.El.t -> url:string -> news:string -> version:string -> bundle:(unit -> Jstr.t) -> crashes:bool ->
  settings:(unit -> unit) option -> unread_changed:(unit -> unit) -> shown:(unit -> bool) -> t
(** [setup_feedback pane ~url ~news ~version ~bundle ~crashes ~settings
    ~unread_changed ~shown]: the chat in its pane. bundle () → its name;
    crashes: crash reports are on (said below the greeting, with settings
    () opening the settings to turn them off). The news (news: the url of
    news.json, written by us with each version) and our answers to this
    browser (GET url?uid=, once it wrote to us) are read at the start, then
    twice a day, and shown among the messages at their times;
    unread_changed () when their number of unread changes; shown (): the
    chat is in sight (read then). *)

val browser_uid : unit -> Jstr.t
(** The random id of this browser (kept in localStorage; for this page only
    when storage is blocked), also sent with crash reports. *)
