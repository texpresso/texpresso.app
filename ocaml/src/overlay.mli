(** The overlay of the edits: the text typed shown in the preview at once,
    before the engine has typeset it (app_preview.ml, app_editor.ml).

    Each page of the output is made of a version of the texts: those sent
    to the engine are numbered (App.text_version), and the engine says
    which it has with its output (rmain.c: post_output). The page of the
    caret is drawn with the edits made in the editor since its version (the
    change log of the editor, composed): its DVI edited, word by word. Each
    version of the page that the output gets (the engine lags behind the
    typing, and holds edits in bursts) is edited again with the changes
    since its own version, until it has the text of the editor.

    A changed place is widened to the words around it; their glyphs are
    replaced by the characters of the words in the editor (without
    ligatures or kerns, for the moment the engine takes), and a move keeps
    the rest of the line after them where the new words end. Words with a
    command, a group, math or a comment, on two lines, or whose characters
    the font does not have are not shown before the engine: nor are the
    other edits of the page, then.

    The texts and changes are CodeMirror's ({!Cm.Text}, {!Cm.Changes}). *)

type t

(** [create preview viewer ~tags ~path ~doc ~head ~version_of ~enabled]:
    tags, the view of the clock log of a page shown (Page_index.tags_of);
    path, the file in the editor; doc, its
    text (a CodeMirror Text), if shown; head, the place of the caret;
    version_of, the version of the texts of an output; enabled, whether to
    show the edits (the settings); justify, whether a line edited keeps its
    width (its spaces stretched or shrunk), else the rest of it moves. *)
val create :
  Preview.t -> Render.viewer -> tags:(int -> Tags.t option) -> path:(unit -> Jstr.t option) ->
  doc:(unit -> Cm.Text.t option) -> head:(unit -> int) -> version_of:(Xdv.doc -> int option) ->
  enabled:(unit -> bool) -> justify:(unit -> bool) -> t

(** [edited t path changes before after]: an edit of the editor. *)
val edited : t -> Jstr.t -> Cm.Changes.t -> Cm.Text.t -> Cm.Text.t -> unit

(** [sent t path doc version]: a version of a file sent to the engine. *)
val sent : t -> Jstr.t -> Cm.Text.t -> int -> unit

(** [opened t path doc version]: a file opened in the editor, its text
    that of version (sent whole to the engine), unless a later version of
    it is known. *)
val opened : t -> Jstr.t -> Cm.Text.t -> int -> unit

(** [drawn ?source t index page]: a page of the output drawn (its layout),
    of source (a document before) if not the output itself; its record for
    a file is made when the overlay needs it. *)
val drawn : ?source:Xdv.doc -> t -> int -> Xdv.result -> unit

(** Show the overlay, after an edit or a page drawn. *)
val update : t -> unit

(** Place the caret in the overlay shown (true; scroll: the pages scrolled
    to it), or none is shown, or not drawn yet, or the caret is not in it
    (false). *)
val move_caret : ?scroll:bool -> t -> bool

val state : t -> string
(** The overlay and its caret, in words (texpresso.caretState()) *)

val layout : t -> int -> (int * Xdv.result) option
(** [layout t index]: the layout of page index drawn last, its index: of
    the overlay shown, else of the output; index -1: of the overlay shown
    (for the tests) *)
