(** CodeMirror 6, as the bundle of vendor/codemirror exports it: typed views
    of its values, for the modules of the editor (spelling, overlay of the
    edits, hints...). index.html imports the bundle and gives it once
    ({!set_bundle}, as texpresso_ocaml.codemirror(cm)). The views are
    values of JavaScript: their types are [Jv.t], for the code that still
    handles them as such. *)

val get : Jv.prop -> Jv.t
(** An export of the bundle ("EditorView", "StateEffect"...). *)

val set_bundle : Jv.t
(** The function of JavaScript that sets the bundle. *)

(** The text of a state (Text). *)
module Text : sig
  type t = Jv.t
  val length : t -> int
  (** In UTF-16 units. *)
end

(** An EditorState. *)
module State : sig
  type t = Jv.t
  val doc : t -> Text.t
end

(** A StateEffect type, and its effects. *)
module Effect : sig
  type t = Jv.t
  type type_ = Jv.t
  val define : unit -> type_
  (** [StateEffect.define()] *)

  val of_ : type_ -> Jv.t -> t
  (** An effect of the type, of a value. *)

  val is : t -> type_ -> bool
end

(** An EditorView. *)
module View : sig
  type t = Jv.t
  val state : t -> State.t
  val dispatch_effects : t -> Effect.t list -> unit
  (** A transaction of these effects only. *)
end

(** The changes of a transaction (ChangeSet). *)
module Changes : sig
  type t = Jv.t
  val map_pos : t -> int -> int -> int
  (** [map_pos c pos assoc]: [c.mapPos(pos, assoc)] (assoc -1 or 1: the
      side a position at an insertion sticks to). *)

  val iter_changed_ranges : t -> (int -> int -> int -> int -> unit) -> unit
  (** [f from_a to_a from_b to_b] for each range changed (a: before, b:
      after). *)
end

(** A Transaction. *)
module Transaction : sig
  type t = Jv.t
  val is_user_event : t -> string -> bool
  val effects : t -> Effect.t list
end

(** A ViewUpdate. *)
module Update : sig
  type t = Jv.t
  val view : t -> View.t
  val doc_changed : t -> bool
  val changes : t -> Changes.t
  val transactions : t -> Transaction.t list
end

(** Widgets: objects with the methods of WidgetType (which the bundle does
    not export). *)
module Widget : sig
  type t = Jv.t
  val make : kind:string -> eq:('a -> 'a -> bool) -> to_dom:(unit -> Brr.El.t) -> 'a -> t
  (** A widget of a value, drawn by [to_dom]: equal to the widgets of the
      same [kind] whose values are equal by [eq]. *)
end

(** Decorations, made with the Decoration of the bundle ([api]). *)
module Decoration : sig
  type api = Jv.t
  type t = Jv.t
  type range = Jv.t
  type set = Jv.t
  val mark : ?attributes:(Jv.prop * Jstr.t) list -> api -> class_:string -> t
  val none : api -> set
  val map : set -> Changes.t -> set
  (** The set moved by changes. *)

  val widget : api -> widget:Widget.t -> side:int -> t
  val range : ?to_:int -> t -> int -> range
  (** The decoration from a position (to another, for marks). *)

  val set : api -> ?sort:bool -> range list -> set
end

(** View plugins, made with the ViewPlugin of the bundle ([api]). *)
module View_plugin : sig
  type api = Jv.t
  val with_decorations :
    ?destroy:('a -> unit) -> api -> create:(View.t -> 'a) -> update:('a -> Update.t -> unit) ->
    decorations:('a -> Decoration.set) -> Jv.t
  (** A plugin with a state: [create] of the view, [update] of the state at
      each update, [decorations] it shows now. *)
end

val queue_microtask : (unit -> unit) -> unit
(** [queueMicrotask(f)] *)
