(* Scanning LaTeX source by hand, the same everywhere (the spell checker,
   the outline, the frames of beamer, the completion): groups and optional
   arguments. Pure: the text as its char codes. *)

type text = { code : int -> int; length : int }
(* (code i: the UTF-16 code unit at i, as Js.Str.code_at) *)

(* The end (after the closing delimiter) of the group opened at i, nested
   groups included; \x skips x, and with comments (the default) %... to
   the end of the line (off where % is text: \url, verbatim): None if
   text[i] is not open_ or it is not closed *)
val group_end : ?comments:bool -> text -> int -> open_:char -> close:char -> int option

(* The first index from i that is not a space, tab or newline *)
val spaces : text -> int -> int

(* The end of the optional arguments from i ([...], <...> for beamer, spaces
   before them included): i if none; comments as for group_end *)
val options_end : ?comments:bool -> text -> int -> int
