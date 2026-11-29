(** The misspelled words underlined on the pages of the preview, with
    TeXpresso's spell checker: the words of the sources (as in the editor)
    mapped to the glyphs by their tags; pages checked once drawn, when the
    typing stops. *)

val setup : unit -> unit
(** The pages checked once drawn (App_preview.on_drawn), again when the
    words are (App_spelling.on_recheck) *)
