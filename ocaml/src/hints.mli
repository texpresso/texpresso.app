(** Hints on the commands, environments and packages: what they do, and the
    documentation of the package defining them (vendor/hints/, see its
    build.sh), for the completion (complete), the definitions and the hover
    of the editor (app_definitions, app_editor_view) and the problems
    (app_problems). The description of \frac and of align, defined in
    amsmath.sty, is in amsmath.sty.json ({ commands, environments }); those
    of LaTeX are in latex.ltx.json, the primitives of the engines in
    primitives.json; the packages and classes are described in
    packages.desc.json. The package of a file is its folder in TeX Live
    (packages.json), its documentation on texdoc.org and CTAN.

    The tables (JSON) are values of JavaScript (Json_value). The names of
    the properties of Object.prototype (\constructor) are looked up in the
    tables as JavaScript does, and fail for an undefined command, with
    another error. *)

val shared : (unit -> 'a) -> unit -> 'a
(** [shared f]: f () once, its result again after (futures shared, as the
    promises of JavaScript). *)

(** Where a name is defined, as the engine says *)
type where = {
  path : Jstr.t;
  (** bundle://FILE for a file of the distribution, a file of the project,
      "?" (not known there), or empty: the format *)
  primitive : bool;
  undefined : bool;  (** undefined where it is used *)
  loaded : Jstr.t -> bool Fut.or_error;  (** whether the document loads that package there *)
}

val defined_in : Jstr.t -> where
(** Defined in a path (not a primitive, not undefined; no package loaded). *)

(** A package: its name and the urls of its documentation and of its page
    on CTAN *)
type package = { pname : Jstr.t; docs : Jstr.t; ctan : Jstr.t }

(** A hint (args, text: strings of the tables) *)
type hint = {
  name : Jstr.t;  (** \frac, an environment; empty for a package *)
  args : Json_value.t;
  text : Json_value.t;
  file : Json_value.t;  (** the file of its table (null: none) *)
  package : package option;
  suggest : Jstr.t list option;  (** an undefined command: the packages defining it, to load *)
  symbol : Json_value.t option;  (** the character of a math symbol (None: no such field, a package) *)
}

val hint_for : ?kind:string -> Jstr.t -> where option -> hint option Fut.or_error
(** [hint_for ?kind name where]: the hint of the control sequence name
    (\frac), or of the environment name (kind "environments"), where it is
    defined (None where it is not known). A command undefined where it is
    (path "?", undefined, with loaded) gets the packages defining it
    (providers.json, the most used first) that the document does not load:
    suggest. The hint of a math symbol has its character (symbols.json). *)

val providers_of : Jstr.t -> Jstr.t list Fut.t
(** The packages defining a command, the most used first. *)

val symbols : unit -> Json_value.t Fut.t
(** The characters of the math symbols, by name (an object). *)

val package_hint : ?kind:string -> Jstr.t -> hint Fut.t
(** The hint of a package (kind "package", the default) or class
    ("class"). *)

val hint_element : hint -> Brr.El.t
(** The hint shown, an element. *)

(** What a hint is about: a control sequence (from: on the backslash), or
    the name of an environment, from–to_ in the document *)
type target = { from : int; to_ : int; environment : Jstr.t option }

val hint_target_at : Cm.State.t -> int -> target option
(** [hint_target_at state pos]: what a hint is about at pos of the
    editor's state. *)

val hover_hints : ?delay:int -> (Cm.View.t -> target -> hint option Fut.t) -> Cm.Extension.t
(** [hover_hints ?delay hint_at]: an extension of the editor showing the
    hint of the control sequence or environment the mouse stays on, after
    delay ms (default 1000); [hint_at view target]: its hint. *)
