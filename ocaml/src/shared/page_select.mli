(** The pages and the editor of their source, with the tags (tags.ml): the
    place of the cursor of the editor on the pages, the caret or the
    selection; the selection made from the pages, as in the editor (a
    click puts the caret at the character clicked, a double-click selects
    the word, a triple-click the line, a drag from there extends the
    selection by characters, words or lines; Shift extends the selection of
    the editor); on touch screens, a long press goes to the source; the
    keys of editing and a menu, forwarded to the editor. For the app
    (app_tags.ml, the editor CodeMirror) and the view of the VS Code
    extension (vscode_view.ml, VS Code's editor). Links: a click puts the
    caret too, a double-click follows them (preview.ml). Without the tags,
    a double-click goes to the source. *)

type item =
  | Separator of { cls : string option; visible : unit -> bool }
  | Item of { label : string; key : string option; cls : string option;
              enabled : text:bool -> read_only:bool -> bool; visible : unit -> bool;
              run : unit -> unit }
(** An entry of the menu: cls, a class (for a stylesheet that hides it);
    enabled, with text selected or not, the file read only or not *)

val edit_items : Page_editor.t -> item list
(** Cut, copy, paste, undo, redo, select all *)

type t

val create :
  preview:Preview.t -> index:Page_index.t -> editor:Page_editor.t -> pages:Brr.El.t ->
  resolve:(Jstr.t -> Jstr.t) -> ?shown:(Jstr.t -> bool) -> stale:(Jstr.t -> bool) -> pending:(unit -> bool) ->
  menu:item list -> ?on_mark:((int * string) option -> unit) ->
  ?on_stack:(Tags.frame list -> Tags.place option -> float -> float -> unit) -> unit -> t
(** pages: the element of the pages (of the preview); resolve: the file of
    the project of a name of the tags; shown: whether a file of the
    project is shown (a click in a file hidden goes further out, see
    Tags.place_of_glyph); stale: the tags of a file are those of
    its text before its edits (the engine has not taken them yet), the
    mark stays;
    pending: the engine works, a place not exact yet stays; on_mark: the
    page and the kind (caret, selection) of the mark placed, or None;
    on_stack: Ctrl-click (or ⌘-click), the stack of the glyph nearest
    (Tags.stack) and the place a click goes to, at the point of the
    viewport. *)

val go_to_source : t -> int * float * float -> unit
(** The source of a point of the pages (page, x, y in bp), in the editor *)

val mark : ?scroll:bool -> t -> unit
(** The place of the cursor of the editor marked: the caret, or the
    selection on the page of its head (scrolled to if asked, or if the
    cursor moved since); the pages showing its line searched first. Placed
    at once with the pages laid out, in particular when a page is drawn. *)

val unmark : t -> unit

val caret_stack : t -> (Tags.frame list * Tags.place option) option Fut.t
(** The caret of the editor marked, the stack of its glyph (Tags.stack)
    and the place a click on it goes to:
    None, not marked (not in the pages, the engine at work) *)

val explain : t -> string list
(** Why the caret is or is not marked, in words (nothing drawn) *)

val cursor_moved : t -> unit

(** Whether the cursor moved since the pages last scrolled to its mark;
    scrolled: they did (to the overlay's caret). *)
val moved : t -> bool
val scrolled : t -> unit
(** The cursor moved or the text changed: the mark kept on screen *)

val show_line : t -> Jstr.t -> int -> bool
(** The glyphs of a line of a file highlighted, or its page (whether it is
    in the pages) *)

val menu_page : t -> int
(** The page of the last menu *)
