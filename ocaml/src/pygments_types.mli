(** Pygments' token types (e.g. "Keyword.Type", ASCII), as the
    LatexFormatter of minted names them, and the scopes of highlight.js as
    such types: minted.ml highlights with highlight.js where Pygments
    would. *)

val style_name : string -> string
(** The name of a type in the macros of the LatexFormatter: the short names
    of the type and its parents, from the root (Keyword.Type: k+kt; Text:
    "", written as it is; Text.Whitespace: +w). *)

val is_comment : string -> bool
val is_string : string -> bool
val is_name : string -> bool
val is_keyword : string -> bool

val containers : string list
(** Scopes that only group others (their text outside them is split as
    plain text). *)

val prose : string list
(** The languages whose plain text is text (Pygments' Text), not names. *)

val scope_type : string -> Jstr.t -> string option -> string
(** [scope_type scope text lang]: the type of a scope of highlight.js,
    from its text and the language (finer types, as Pygments has them). *)

val split_plain : Jstr.t -> (string * Jstr.t) Dynarray.t -> unit
(** [split_plain text out]: the text outside the scopes of highlight.js
    (names, numbers, operators, punctuation), as the lexers of Pygments
    split it, added to out. *)
