(** Spell checking (spell.ml): off, by the browser, or by TeXpresso with the
    dictionaries of vendor/dictionaries (in the languages of the document,
    and those chosen). The prose of LaTeX sources, plain text files. Sets
    the hooks spell_mode, dictionary_list and set_spell of App. *)

val spell_for : Jstr.t option -> Cm.Extension.t
(** The extension of the editor that checks a file (its path, if any) *)

val setup : unit -> unit

(** {1 For the preview} (app_page_spelling.ml) *)

val spell_mode : unit -> string
(** "off", "browser" or "custom" (TeXpresso's) *)

val kind_of : Jstr.t -> string option
(** The kind of text of a file, by its extension: "latex", "prose", or None
    (not checked) *)

val speller : Spell.speller Lazy.t

val use_spell_languages : unit -> unit
(** Load the dictionaries of the settings and of the document, if need be *)

val on_recheck : (unit -> unit) list ref
(** Called when the words are to be checked again (new dictionaries, a word
    added) *)
