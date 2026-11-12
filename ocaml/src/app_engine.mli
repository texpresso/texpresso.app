(** The engine: a menu in the header, and the other engine offered when the
    document seems to need it: its main file asks for it (a magic comment),
    or the errors of TeX are those of the other engine. Also: the files of
    the project as TeX names them, the first error, the tabs of the bottom
    pane. *)

val magic_engine : Jstr.t -> Jstr.t option
(** The engine a document asks for: "% !TEX program = lualatex" (or
    TS-program, of TeXShop) in its first lines *)

val text_of_data : Json_value.t -> Jstr.t
(** A file of the project (or a value of a test: a string, bytes...) as
    text *)

val show_fix : unit -> unit
(** The other engine offered (in the menu and the problems), if the
    document seems to need it, unless dismissed *)

val items : unit -> Menubar.item list
(** The Engine submenu *)

val project_file : Jstr.t -> Jstr.t
(** A file name as TeX opened it, as the project has it: "chapter.tex"
    for "chapter" (the extensions .tex, .sty, .cls, .bib tried) *)

val first_error : unit -> Jstr.t option
(** The message of the first error of the problems, and where:
    "... (file, line n)" *)

val setup : unit -> unit
