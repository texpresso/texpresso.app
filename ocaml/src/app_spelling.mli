(** Spell checking (spell.ml): off, by the browser, or by TeXpresso with the
    dictionaries of vendor/dictionaries (in the languages of the document,
    and those chosen). The prose of LaTeX sources, plain text files. Sets
    the hooks spell_mode, dictionary_list and set_spell of App. *)

val spell_for : Jstr.t option -> Cm.Extension.t
(** The extension of the editor that checks a file (its path, if any) *)

val setup : unit -> unit
