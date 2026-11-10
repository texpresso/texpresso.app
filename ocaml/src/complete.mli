(** Completion and definitions from the engine, as TeXpresso's editor modes
    (emacs/texpresso.el): the engine knows the control sequences defined at
    each place of the document, with the catcodes there, and where each was
    defined (tex_query in engine/src/rmain.c, through worker). Used by
    app_definitions (completion, F12), app_problems and app_views.

    The context and the result of a completion are those of CodeMirror, the
    questions and answers of the engine (messages to its worker) values of
    JavaScript. *)

val query : (string * int) list
(** The kinds of questions to the engine, by name: complete, prefix,
    environments, definition, trace. *)

(** A \label{NAME} of a source (line from 1) *)
type label = { label : Jstr.t; file : Jstr.t; line : int }

val tex_completion :
  ask:(Jv.t -> Jv.Jarray.t Fut.t) -> path:(unit -> Jstr.t option) -> labels:(unit -> label list) ->
  files:(unit -> string array Fut.t) -> Jv.t
(** A completion source of CodeMirror: commands, environments, packages,
    classes, labels and citations. [ask question]: the fields of the
    engine's answer (null: no engine), question [{ kind, path, line,
    column, arg, flag }]; path (): the path of the file edited; labels ():
    those of the sources; files (): the names of the files of the bundle.
    Their options show the hint of the command or package (hints). *)

val from_bytes : Jstr.t -> int -> int
(** [from_bytes text b]: the UTF-16 index of the byte offset b of text
    (UTF-8). *)

(** The definition of a control sequence, as the engine has it *)
type definition = {
  name : Jstr.t;  (** (empty: no control sequence there) *)
  defined : [ `At of Jstr.t * int * int  (** path (bundle://NAME: of the bundle), line, column in bytes *)
            | `Not of Jstr.t  (** why: undefined, primitive... *) ];
}

val definition_at : Jv.t -> int -> (Jv.t -> Jv.Jarray.t Fut.t) -> Jstr.t -> definition option Fut.t
(** [definition_at state pos ask path]: the definition of the control
    sequence at pos of the editor's state (None: no engine). *)
