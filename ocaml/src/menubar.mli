(** The main menu: a bar of menus (Project, Edit, View...), as in desktop
    apps, so that the actions can be read rather than guessed from icons
    (app_menu; also the engine's menu, app_engine).

    The items are made when a menu opens (their state is that of the
    moment). A menu opens on a click, then the others on hover; the arrow
    keys move in and between the menus, Enter runs an item, Esc closes. F10
    goes to the bar. *)

(** An item of a menu *)
type item =
  | Separator
  | Heading of Jstr.t  (** a title of a group of items (not an action) *)
  | Item of {
      label : Jstr.t;
      action : (unit -> unit) option;
      shortcut : Jstr.t option;  (** shown, e.g. "Ctrl+S" (the keys are handled elsewhere) *)
      checked : bool option;  (** None: not checkable *)
      radio : bool;  (** one of a group of choices (a bullet), not on/off (a check) *)
      disabled : bool;
      hidden : bool;
      submenu : item list option;
    }

(** A menu of the bar: its trigger's label and tooltip, and its items,
    made each time it opens *)
type menu = { label : Jstr.t; title : Jstr.t option; items : unit -> item list }

(** A menu bar *)
type t

val create : ?compact:(unit -> bool) -> ?f10:bool -> Brr.El.t -> menu list -> t
(** [create nav menus] makes the bar in the element nav. compact (): one ☰
    menu of all the menus instead (default: never); f10: false for a menu
    that is not the main one (F10 goes to the main one). *)

val popup : ?focus:bool -> Brr.El.t -> (unit -> item list) -> unit
(** [popup button items] opens a menu below button, a button that is not of
    a bar (the ⋯ of a row of a list), or closes it if it is open. focus:
    its first item (opened from the keyboard). *)

val render : t -> unit
(** Make the triggers again, after compact () changed. *)
