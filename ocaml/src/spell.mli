(** Spell checking in the editor (app_spelling.ml), in two ways.

    By the browser's spell checker: the text of the editor is checked
    (spellcheck="true"), except what is not prose in a LaTeX source
    (spellcheck="false" on it): commands, math, comments, labels,
    references, citations, file and package names, lengths, colors,
    verbatim... The languages are those of the browser; the one of the
    document (babel, polyglossia) is given as the lang of the text, which
    some browsers follow.

    Or by TeXpresso's own (hunspell.ml, in a worker: spell_worker.ml), with
    the dictionaries of vendor/dictionaries: misspelled words are
    underlined, in one language or several.

    Views, states and extensions are those of CodeMirror (Cm). *)

(** {1 Languages} *)

val languages_of : Jstr.t -> string list
(** The languages of a LaTeX source (["fr"; "en"]...), the main one first:
    babel's (main=, or its last option, or the class's options it takes),
    polyglossia's. *)

val language_of : Jstr.t -> string option
(** The main one. *)

(** {1 The browser's} *)

val spell_checking : string -> string option -> Cm.Extension.t
(** [spell_checking kind lang]: the editor extension, for [kind] "latex" or
    "prose", and the language, if known. *)

(** {1 TeXpresso's} *)

type speller
(** The spell checker's worker, its results and the words added (in this
    browser). *)

val speller : (unit -> unit) -> speller
(** [speller on_change]: [on_change ()] when the words are to be checked
    again (new dictionaries, a word added). *)

val use : speller -> Jstr.t list -> Jstr.t list Fut.t
(** The dictionaries in use (file names in vendor/dictionaries, "en_US"...):
    those that could not be loaded. *)

val custom_spelling : speller -> string -> Cm.Extension.t
(** The editor extension underlining the misspelled words, for [kind]
    "latex" or "prose". *)

val recheck : Cm.Effect.type_ Lazy.t
(** The effect that has the extension check the words again. *)

(** A word of the text. *)
type word = { from : int; to_ : int; word : Jstr.t }

val misspelled_at : Cm.View.t -> int -> word option
(** The word underlined at a position of the view, if any. *)

val suggest : speller -> Jstr.t -> Jstr.t list Fut.t
(** Words to suggest instead. *)

val add_word : speller -> Jstr.t -> unit
(** Take the word as right, in this browser. *)

(** {1 Words of other texts} (the preview's, app_page_spelling.ml) *)

val skip_ranges : Jstr.t -> (int * int) list
(** The ranges of a LaTeX source that are not prose (commands, math,
    comments, labels...), in order *)

val words_in : ?ranges:(int * int) list -> string -> Jstr.t -> int -> int -> word list
(** [words_in ?ranges kind text from to_]: the words of text, for [kind]
    "latex" or "prose", that overlap from..to_ (offsets in text); ranges:
    [skip_ranges text], if known *)

val check : speller -> Jstr.t list -> unit Fut.t
(** Have the words checked (once done: {!known}) *)

val known : speller -> Jstr.t -> bool
(** Whether a word was checked, with the dictionaries in use *)

val wrong : speller -> Jstr.t -> bool
(** A word checked and misspelled, not added *)
