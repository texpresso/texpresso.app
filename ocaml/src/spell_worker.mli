(** The spell checker of the editor (spell.ml), away from the page, in the
    spell checker's worker (spell_checker.ml): it loads the Hunspell
    dictionaries of vendor/dictionaries (hunspell.ml), and checks words
    against all those in use: a word is right when one of the languages
    has it.

    Messages: [{ id, type: 'use', files }] → [{ id, missing: [file] }],
    [{ id, type: 'check', words }] → [{ id, bad: [word] }],
    [{ id, type: 'suggest', word }] → [{ id, words: [word] }]. *)

val main : unit -> unit
(** Answer the messages of the page. *)
