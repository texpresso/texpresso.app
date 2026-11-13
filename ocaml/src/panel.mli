(** The panel in a corner (index.html, #feedback-dialog), its tabs the
    feedback chat (feedback.ml) and AI assistance (assist), each a
    .pane[data-tab]; set up by app_assistance.

    The panel moves by its header, and is resized by the grips at its
    corners; it keeps to the corner of the window nearest to where it was
    left. A double-click on the header puts it back. Kept in this browser:
    the corner and the distances to it, a size per tab; always on screen.
    Not on small screens, where it lies along the bottom. *)

type t = {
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

val setup : Brr.El.t -> closed:(unit -> unit) option -> t
(** [setup dialog ~closed]: closed () when people close the panel. *)

