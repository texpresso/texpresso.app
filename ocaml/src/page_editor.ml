(* The editor of the source, as the view of the pages sees it (page_select.ml):
   the app's (CodeMirror, app_tags.ml) or VS Code's (vscode_view.ml,
   through the extension). Places as the tags have them: lines from 1,
   columns in code points from 0. *)

type pos = { line : int; column : int }

(* The file shown in the editor, its selection *)
type selection = { path : Jstr.t; anchor : pos; head : pos }

(* What a selection made from the pages goes by: a click, a double-click, a
   triple-click (the line, with its end) *)
type by = Char | Word | Line

(* Where it starts: the anchor of the editor (Shift), or a place, its
   character, word or line *)
type anchor = Editor | Place of pos

(* Editing from the pages, forwarded to the editor *)
type action = Cut | Copy | Paste | Undo | Redo | Select_all

let action_name = function
  | Cut -> "cut" | Copy -> "copy" | Paste -> "paste" | Undo -> "undo" | Redo -> "redo" | Select_all -> "selectAll"

type t = {
  selection : unit -> selection option;
  (* the file shown, editable, and its selection; None: none *)
  is_open : Jstr.t -> bool;
  (* whether this file is the one shown *)
  open_file : Jstr.t -> unit;
  go_to : Jstr.t -> pos -> unit;
  (* the caret at a place of a file, shown (from the pages: its source) *)
  place_caret : Jstr.t -> pos -> unit;
  (* the caret there, unless the place is in the selection (a right click) *)
  select : Jstr.t -> anchor -> pos -> by -> unit;
  (* the selection from the anchor to the place (a drag), of the file shown *)
  selected_text : unit -> Jstr.t;
  read_only : unit -> bool;
  replace_selection : Jstr.t -> [ `Cut | `Paste ] -> unit;
  edit : action -> unit;
  focus : unit -> unit;
}
