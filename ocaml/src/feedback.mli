(** The panel in a corner (index.html, #feedback-dialog), its tabs the
    feedback chat and AI assistance (assist), each a .pane[data-tab]; set
    up by app_assistance.

    The panel moves by its header, and is resized by the grips at its
    corners; it keeps to the corner of the window nearest to where it was
    left. A double-click on the header puts it back. Kept in this browser:
    the corner and the distances to it, a size per tab; always on screen.
    Not on small screens, where it lies along the bottom.

    The feedback chat: people write as in a messenger, a few words at a
    time. Each message goes to the feedback url (config.js; saved by
    cloudflare/feedback.js) with the version of the app, the bundle of the
    project and a random id of this browser (uid), never the document. A
    name and an e-mail are asked after the first message, optional: sent
    alone, they belong to the messages of the same uid. *)

(** The panel *)
type panel = {
  enable : string -> bool -> unit;
  (** [enable tab on]: a tab shown or not (the tab bar: with two) *)
  open_ : string option -> unit;
  (** shows the panel, expanded, at a tab (None: the current one); a click
      on its header collapses it to the header, or expands it *)
  restore : bool -> unit;
  (** [restore open_] shows the panel as it was left in this browser (open,
      collapsed, closed), or open if never (and open_) *)
  refresh : unit -> unit;
  (** the header again: the title and the subtitle of the tab's pane
      (data-title, data-subtitle) *)
  tabs : unit -> string list;
  (** the tabs enabled, in the order of the page *)
}

val setup_panel : Brr.El.t -> closed:(unit -> unit) option -> panel
(** [setup_panel dialog ~closed]: closed () when people close the panel. *)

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
