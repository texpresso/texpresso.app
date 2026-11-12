(** The chat of a shared project, a tab of the panel (Chat, beside Feedback
    and AI) shown while the project is shared. Its messages are in the Yjs
    document of the project: at once for those who have it open, later for
    the others. A message may point to a place of a text file (the cursor
    or the selection, sent from the menu of the editor or of the preview,
    or by 📍), which follows the edits; a click selects it in the editor.
    Messages of the others are counted until read, and told. *)

val setup : unit -> unit
(** After the panel (app_assistance.ml) and the editor *)
