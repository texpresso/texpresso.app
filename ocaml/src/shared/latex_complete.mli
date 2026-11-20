(** The parts of completion that do not depend on the editor: what the
    text before the cursor is (the argument of a command, the environment
    open, math, the command before), the answers of the engine to the
    questions of completion (tex_query, groups of 5 fields), the details
    shown, the ranking by the usage table (vendor/usage/usage.json, a value
    of JavaScript). Used by the app (complete.ml, with CodeMirror) and the
    VS Code extension (vscode_complete.ml). Offsets and columns in UTF-16
    units. *)

(** {1 The text} *)

(** The argument of a command completed (\begin, \ref, \cite,
    \usepackage...): its kind (environment, package, class, label,
    citation), the command, the start of the name being typed in the line *)
type argument = { kind : string; command : Jstr.t; start : int }

val argument_context : Jstr.t -> int -> argument option
(** [argument_context line column]: the argument before the column, after
    its brace or the comma of a list *)

val open_environment : Jstr.t -> int -> Jstr.t option
(** [open_environment text end_]: the environment open at offset end_ of
    the text (out of the comments) *)

val base : Jstr.t -> Jstr.t
(** The name of a path, after its last / *)

(** Where the cursor is, for the ranking: in math, in the preamble (or a
    package), the innermost environment (not document), the command before *)
type context = { math : bool; preamble : bool; environment : Jstr.t option; previous : Jstr.t option }

val context_of : Jstr.t -> Jstr.t -> context
(** [context_of head path]: that of the end of head, the text before the
    place in the file path *)

val count_uses : Jstr.t -> int Js.Tbl.t
(** How many times a text uses each command (by its name) and environment
    (begin\{NAME\}) *)

(** {1 The answers of the engine} *)

(** An item: name, kind (macro, primitive...), path (bundle://FILE for a
    file of the distribution), line, text (of a macro) *)
type item = { name : Jstr.t; ikind : Jstr.t; path : Jstr.t; line : float; itext : Jstr.t }

val items : ?from:int -> Jstr.t list -> item list
(** The items of the fields of an answer, from the field from *)

val place : item -> Jstr.t
(** Where an item is defined, for its detail: "file.tex:12", "format" *)

val label_detail : string -> Jstr.t -> Jstr.t
(** [label_detail kind text]: the detail of a label (its number and page)
    or a citation (its text), from the text of the macro \r\@NAME or \b\@KEY *)

val types : Jstr.t -> string
(** The type of an option of CodeMirror for a kind of item *)

val max_options : int
(** As many as the engine gives (more were left out) *)

(** {1 The ranking} *)

val share : Json_value.t -> string -> Jstr.t -> float
(** [share table kind name]: the share of the documents of the usage table
    using it *)

val boost : Json_value.t -> string -> Jstr.t -> float
(** From the share: 0 to 25 *)

val rank : Json_value.t -> context -> int Js.Tbl.t -> string -> Jstr.t -> float
(** [rank table context uses kind name]: the boost of a command or
    environment (kind: commands, environments) where the cursor is: its
    share there, how much more it is used in the environment or after the
    command before, how many times the document uses it (uses); below 99 *)

(** {1 Patterns} *)

val control_before_re : Brr.Regexp.t
(** A control sequence being typed, at the end of a text *)

val name_end_re : Brr.Regexp.t
(** A character ending the name of an argument *)

val valid_argument_re : Brr.Regexp.t
val valid_command_re : Brr.Regexp.t
(** What can be typed on in a name with the options still valid *)
