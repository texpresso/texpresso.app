(** A spell checker reading Hunspell dictionaries (.aff and .dic), as
    LibreOffice and Firefox have them, for the spell checker's worker
    (spell_worker.ml). The words are looked up, not expanded: a word is in
    the dictionary, or a root of it is with the affixes (prefix, suffix,
    both, or two suffixes) that make it, or it is a compound of such words.
    Suggestions are the words one edit away (the replacements of the
    dictionary, keys, characters to try), and splits in two words.

    What is left out: COMPOUNDRULE (en_US's ordinals: the words with digits
    are not checked), CHECKCOMPOUND* restrictions, morphology, n-gram
    suggestions.

    Text is in strings of JavaScript (offsets and lengths in UTF-16 units,
    as the dictionaries are read). *)

type t
(** A dictionary (with a cache of the words looked up). *)

val create : Jstr.t -> Jstr.t -> t
(** [create aff dic]: the dictionary of the texts of its two files. *)

val check : t -> Jstr.t -> bool
(** True when the word is spelled right (also capitalized, at the start of
    a sentence, or in capitals). *)

val suggest : t -> Jstr.t -> Jstr.t list
(** Words to suggest instead, best first (8 at most). *)
