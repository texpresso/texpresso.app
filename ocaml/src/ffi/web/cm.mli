(** CodeMirror 6, as the bundle of vendor/codemirror exports it: its values
    as abstract types, and what the app does with them (the editor, its
    states and texts, transactions and their changes, extensions,
    decorations, plugins). index.html imports the bundle and gives it once
    ({!set_bundle}, as texpresso_ocaml.codemirror(cm)). *)

val set_bundle : Exports.t
(** The function of JavaScript that sets the bundle. *)

(** The text of a state (Text): positions in UTF-16 units, lines from 1. *)
module Text : sig
  type t

  val length : t -> int
  val lines : t -> int
  (** The number of lines. *)

  (** A line: its start and end (before the line break), its number. *)
  type line = { from : int; to_ : int; number : int }

  val line : t -> int -> line
  (** [doc.line(n)] (n from 1). *)

  val line_at : t -> int -> line
  (** [doc.lineAt(pos)] *)

  val slice_string : t -> int -> int -> Jstr.t
  (** [text.sliceString(from, to)] *)

  val to_string : t -> Jstr.t
  (** [text.toString()] *)

  val equal : t -> t -> bool
  (** The same text ([===]: texts are immutable, shared by the states that
      did not change them). *)
end

(** The changes of a transaction (ChangeSet). *)
module Changes : sig
  type t

  val map_pos : t -> int -> int -> int
  (** [map_pos c pos assoc]: [c.mapPos(pos, assoc)] (assoc -1 or 1: the
      side a position at an insertion sticks to). *)

  val iter_changed_ranges : t -> (int -> int -> int -> int -> unit) -> unit
  (** [f from_a to_a from_b to_b] for each range changed (a: before, b:
      after). *)

  val iter_changes : t -> (int -> int -> int -> int -> Text.t -> unit) -> unit
  (** [f from_a to_a from_b to_b inserted] for each change. *)

  val compose : t -> t -> t
  (** [a.compose(b)]: a then b. *)

  val invert : t -> Text.t -> t
  (** [changes.invert(doc)]: the changes back to doc, the text they apply
      to. *)

  val length : t -> int
  (** [changes.length]: the length of the text they apply to. *)

  val empty : t -> bool
end

(** A change to make: [{ from, to, insert }] (to: none for an insertion). *)
type change = { from : int; to_ : int option; insert : Jstr.t }

(** Effects (StateEffect), of types made with {!define}: signals, without
    a value. *)
module Effect : sig
  type t
  type type_

  val define : unit -> type_
  (** [StateEffect.define()] *)

  val signal : type_ -> t
  (** An effect of the type (of no value: null). *)

  val is : t -> type_ -> bool
end

(** Selections (EditorSelection) and their ranges. *)
module Selection : sig
  type t
  type range

  val main : t -> range
  val ranges : t -> range list
  val anchor : range -> int
  val head : range -> int
  val from : range -> int
  val to_ : range -> int
  val empty : range -> bool

  val cursor : int -> range
  (** [EditorSelection.cursor(pos)] *)

  val range : int -> int -> range
  (** [EditorSelection.range(anchor, head)] *)

  val create : ?main:int -> range list -> t
  (** [EditorSelection.create(ranges, main)] *)

  val single : ?head:int -> int -> t
  (** [EditorSelection.single(anchor, head)] *)
end

(** Extensions of the editor (a plugin, a keymap, a theme, a list of
    them...). *)
module Extension : sig
  type t

  val empty : t
  (** [[]], no extension. *)

  val list : t list -> t
  val highest : t -> t
  (** [Prec.highest(e)] *)

  val export : string -> t
  (** An extension the bundle exports as such ("basicSetup", "oneDark",
      "lineWrapping"...: of the bundle, or of EditorView when it has it). *)
end

(** Compartments: parts of the configuration that change. *)
module Compartment : sig
  type t

  val create : unit -> t
  (** [new Compartment()] *)

  val of_ : t -> Extension.t -> Extension.t
  (** The extension in the compartment ([c.of(e)]). *)
end

(** An EditorState. *)
module State : sig
  type t

  val doc : t -> Text.t
  val selection : t -> Selection.t
  val slice_doc : t -> int -> int -> Jstr.t
  (** [state.sliceDoc(from, to)] *)

  val line_break : t -> Jstr.t

  val create : ?selection:Selection.t -> doc:Jstr.t -> Extension.t -> t
  (** [EditorState.create({ doc, selection, extensions })] *)

  val equal : t -> t -> bool
  (** [===] *)
end

(** A Transaction. *)
module Transaction : sig
  type t

  val is_user_event : t -> string -> bool
  val effects : t -> Effect.t list
  val doc_changed : t -> bool
  val changes : t -> Changes.t
  val start_state : t -> State.t
  val state : t -> State.t
end

(** An EditorView. *)
module View : sig
  type t

  val state : t -> State.t

  val dispatch :
    ?changes:change list -> ?selection:Selection.t -> ?anchor:int -> ?head:int -> ?effects:Effect.t list ->
    ?scroll_into_view:bool -> ?user_event:string -> t -> unit
  (** A transaction: [view.dispatch({ changes, selection, effects,
      scrollIntoView, userEvent })] (a selection by [anchor] and [head]: [{
      anchor, head }]). *)

  val dispatch_effects : t -> Effect.t list -> unit
  (** A transaction of these effects only. *)

  val set_state : t -> State.t -> unit
  val focus : t -> unit
  val has_focus : t -> bool
  val dom : t -> Brr.El.t
  val content_dom : t -> Brr.El.t
  val scroll_dom : t -> Brr.El.t

  val pos_at_coords : t -> x:float -> y:float -> int option
  (** [view.posAtCoords({ x, y })] *)

  val coords_at_pos : t -> int -> Dom.rect option
  (** [view.coordsAtPos(pos)] (its left, right, top, bottom; width and
      height 0) *)

  (** A block of lines: [view.lineBlockAtHeight(h)]... *)
  type block = { from : int; to_ : int; top : float; height : float }

  val line_block_at_height : t -> float -> block
  val document_top : t -> float

  val read_layout : t -> (unit -> 'a) -> 'a option
  (** [f ()], reading the layout of the view ([document_top],
      [line_block_at_height]...), or [None] when CodeMirror refuses it
      ("Reading the editor layout isn't allowed during an update": a
      handler run synchronously by an update, such as pagehide) *)

  val visible_ranges : t -> (int * int) list
  (** [view.visibleRanges]: from, to. *)

  val scroll_snapshot : t -> Effect.t
  (** [view.scrollSnapshot()]: an effect that scrolls back there. *)

  val scroll_into_view : ?y:string -> ?y_margin:int -> int -> Effect.t
  (** [EditorView.scrollIntoView(pos, { y, yMargin })] *)

  val reconfigure : Compartment.t -> Extension.t -> Effect.t
  (** [c.reconfigure(e)] *)

  val create : ?parent:Brr.El.t -> State.t -> t
  (** [new EditorView({ state, parent })] *)
end

(** A ViewUpdate (of the editor, or of a view plugin). *)
module Update : sig
  type t

  val view : t -> View.t
  val state : t -> State.t
  val start_state : t -> State.t
  val doc_changed : t -> bool
  val selection_set : t -> bool
  val viewport_changed : t -> bool
  val focus_changed : t -> bool
  val changes : t -> Changes.t
  val transactions : t -> Transaction.t list

  val listener : (t -> unit) -> Extension.t
  (** [EditorView.updateListener.of(f)] *)
end

(** Keymaps: [keymap.of(bindings)]. *)
module Keymap : sig
  (** A key and its command (true: handled). *)
  type binding = { key : string; run : View.t -> bool; shift : (View.t -> bool) option; prevent_default : bool }

  val binding : ?shift:(View.t -> bool) -> ?prevent_default:bool -> string -> (View.t -> bool) -> binding
  val of_ : binding list -> Extension.t
end

(** Widgets: objects with the methods of WidgetType (which the bundle does
    not export). *)
module Widget : sig
  type t
  val make : kind:string -> eq:('a -> 'a -> bool) -> to_dom:(unit -> Brr.El.t) -> 'a -> t
  (** A widget of a value, drawn by [to_dom]: equal to the widgets of the
      same [kind] whose values are equal by [eq]. *)
end

(** Decorations, made with a Decoration ([api]: the bundle's, or another
    given to the module that makes them). *)
module Decoration : sig
  type api
  type t
  type range
  type set

  val default : unit -> api
  (** The Decoration of the bundle. *)

  val mark : ?attributes:(string * Jstr.t) list -> api -> class_:string -> t
  val none : api -> set
  val map : set -> Changes.t -> set
  (** The set moved by changes. *)

  val widget : api -> widget:Widget.t -> side:int -> t
  val range : ?to_:int -> t -> int -> range
  (** The decoration from a position (to another, for marks). *)

  val set : api -> ?sort:bool -> range list -> set
end

(** View plugins, made with a ViewPlugin ([api]: the bundle's, or another
    given to the module that makes them). *)
module View_plugin : sig
  type api

  val default : unit -> api
  (** The ViewPlugin of the bundle. *)

  val with_decorations :
    ?destroy:('a -> unit) -> api -> create:(View.t -> 'a) -> update:('a -> Update.t -> unit) ->
    decorations:('a -> Decoration.set) -> Extension.t
  (** A plugin with a state: [create] of the view, [update] of the state at
      each update, [decorations] it shows now. *)
end

val queue_microtask : (unit -> unit) -> unit
(** [queueMicrotask(f)] *)

(* B2 group 6: the view for the console, Vim keys *)

val view_jv : View.t -> Jv.t
(** The view as a value of JavaScript, for a binding that gives it to
    JavaScript (the console: texpresso.editor). *)

(** Vim keys: the module vendor/codemirror/vim.js (@replit/codemirror-vim),
    loaded on demand. *)
module Vim : sig
  type t

  val load : unit -> (t, Js_error.t) result Fut.t
  (** [import("vendor/codemirror/vim.js")] *)

  val define_ex : t -> string -> string -> (unit -> unit) -> unit
  (** [define_ex m name prefix f]: an Ex command ([Vim.defineEx]). *)

  val extension : t -> Extension.t
  (** [vim({ status: true })]: the keys, with the status bar. *)

  type commands
  (** The commands of the CodeMirror 5 adapter of a view (those of :undo,
      u...). *)

  val commands : t -> View.t -> commands option
  (** [getCM(view)?.constructor.commands], if there are some. *)

  val override : commands -> string -> (unit -> bool option) -> unit
  (** [override commands name f]: the command runs [f] instead: its result
      as a boolean, or (None) the command as it was. *)
end

(** {1 B2 group 5: the views (app_views, app_slides, app_outline, app_layout, app_preview)} *)

val request_measure : View.t -> unit
(** [view.requestMeasure()]: the layout of the editor measured again (its
    size changed). *)

val read_only : State.t -> bool
(** [!!state.readOnly] *)

val change_by_range :
  ?user_event:string -> ?scroll_into_view:bool -> View.t -> (Selection.range -> change list * Selection.range) -> unit
(** A transaction of [state.changeByRange(f)] (for each range of the
    selection, its changes and its range after them), dispatched with its
    userEvent and scrollIntoView. *)

(* B2 group 4: the chat, AI assistance *)

val state_read_only : State.t -> bool
(** [state.readOnly] *)

val state_changes : State.t -> change list -> Changes.t
(** [state.changes(specs)]: the changes, as a set (to map positions through
    them before they are made). *)

(* B2 group 3: the editor (texts, states, keys, setups, completion, plugins
   with handlers) *)

(** More of texts. *)
module Text_chunks : sig
  val iter : Text.t -> (Jstr.t -> bool) -> unit
  (** [iter text f]: [f chunk] for the chunks of the text in order
      ([text.iter()]: the lines, their breaks apart), while it gives
      true. *)

  val utf8_length : Text.t -> int
  (** The UTF-8 bytes of the text. By the tree of the text
      ([text.children]), the bytes of each node kept (in a WeakMap): an edit
      makes only the nodes over it, the others shared with the text before;
      leaves too). *)

  val utf8_offset : Text.t -> int -> int
  (** [utf8_offset text pos]: the UTF-8 bytes of its first pos units (as
      {!Utf.utf8_length} of the string; past the end: all), in the depth of
      the tree, not the length of the text. *)

  val units_of_utf8 : Text.t -> int -> int
  (** [units_of_utf8 text b]: the units of the text before its byte b (a
      character b is in: with it), by the tree *)

  val byte_reader : Text.t -> int -> int
  (** [byte_reader text]: [byte_at text], keeping the leaf last read (its
      bytes: read one after the other, as along a line, without the tree) *)

  val byte_at : Text.t -> int -> int
  (** [byte_at text off]: the byte off of its UTF-8 (-1 out of it), by the
      tree, the bytes of each leaf kept (a WeakMap). *)
end

(** More of states and views. *)
module Editing : sig
  val read_only : State.t -> bool
  (** [state.readOnly] *)

  val char_categorizer : State.t -> int -> Jstr.t -> int
  (** [state.charCategorizer(pos)]: the CharCategory of a character there
      (0 word, 1 space, 2 other). *)

  val replace_selection : View.t -> Jstr.t -> user_event:string -> unit
  (** [view.dispatch(state.replaceSelection(text), { userEvent,
      scrollIntoView: true })] *)

  val run_bound : View.t -> platform:string -> (Jstr.t -> bool) -> bool
  (** The commands of the keymaps of the view's state ([state.facet(keymap)],
      in order) whose key ([binding[platform]], else [binding.key]) is one
      of these run, as if typed, until one returns true(thy): whether one
      did. *)

  val pos_near_coords : View.t -> x:float -> y:float -> int
  (** [view.posAtCoords({ x, y }, false)]: the position nearest. *)

  val destroy : View.t -> unit
  (** [view.destroy()] *)
end

(** Extensions of the bundle, and made of values. *)
module Setup : sig
  val stex : unit -> Extension.t
  (** [StreamLanguage.define(stex)]: (La)TeX. *)

  val read_only : bool -> Extension.t
  (** [EditorState.readOnly.of(b)] *)

  val content_attributes : (string * Jstr.t) list -> Extension.t
  (** [EditorView.contentAttributes.of(attributes)] *)

  val base_theme : (string * (string * string) list) list -> Extension.t
  (** [EditorView.baseTheme(spec)]: the styles of selectors. *)

  val keymap : exports:string list -> Keymap.binding list -> Extension.t
  (** [keymap.of(bindings)], the bindings the bundle exports first
      ("indentWithTab"...). *)

  val y_collab : Yjs.text -> Yjs.Awareness.t -> undo_manager:Yjs.Undo_manager.t -> Extension.t
  (** [yCollab(ytext, awareness, { undoManager })]: the text edited in a
      Y.Text. *)
end

(** Completion: a source, given as the language data of the states. *)
module Completion : sig
  type context

  val state : context -> State.t
  val pos : context -> int
  val explicit : context -> bool
  val aborted : context -> bool

  (** An option: [{ label, type, detail, boost, info, apply }] (info: an
      element shown beside, or none; picked: run once its label is
      inserted, as the apply of the option). *)
  type option_ = {
    label : Jstr.t;
    type_ : string;
    detail : Jstr.t;
    boost : float option;
    info : (unit -> Brr.El.t option Fut.or_error) option;
    picked : (unit -> unit) option;
  }

  (** A result: [{ from, to, options, validFor }] *)
  type result = { from : int; to_ : int option; options : option_ list; valid_for : Brr.Regexp.t option }

  val language_data : (context -> result option Fut.or_error option) -> Extension.t
  (** [EditorState.languageData.of(() => [{ autocomplete: source }])], one
      array made once (the completion goes on while its source is the
      same); [source context]: a promise of its result (an error rejects
      it), or null (None) at once. *)
end

(** More of decorations. *)
module Decorations : sig
  val mark_attributes : Decoration.api -> (string * Jstr.t) list -> Decoration.t
  (** [Decoration.mark({ attributes })] *)

  val between : Decoration.set -> int -> int -> (int -> int -> unit) -> unit
  (** [set.between(from, to, f)]: [f from to] for the decorations there. *)
end

(** View plugins in full: [ViewPlugin.fromClass(cls, { decorations,
    eventHandlers, provide })]. *)
module Plugin : sig
  type 'a handler

  val handler : 'e Brr.Ev.type' -> ('a -> 'e Brr.Ev.t -> unit) -> 'a handler
  (** A handler of the events of the content (of the state of the plugin
      of the view, [view.plugin(spec)]). *)

  val make :
    ?decorations:('a -> Decoration.set) -> ?handlers:'a handler list -> ?provide:(unit -> Extension.t) ->
    create:(View.t -> 'a) -> update:('a -> Update.t -> unit) -> destroy:('a -> unit) -> unit -> Extension.t
  (** A plugin with a state: [create] of the view, [update] of the state at
      each update, [destroy] at the end; the decorations it shows, its
      handlers, the extensions it provides. *)
end
