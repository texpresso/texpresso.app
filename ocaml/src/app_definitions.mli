(** Questions to the engine (tex_query, see worker.ml), and what they give
    the editor: completion (complete.ml), the hints of control sequences
    (hints.ml), going to definitions (in the project, or shown from the
    distribution). Sets the hooks ask_engine, show_bundle_file and
    package_loaded of App. *)

val ask : Json_value.t -> Json_value.t Fut.t
(** A question to the engine (see QUERY in complete.ml): its answer, or
    null *)

val answered : Json_value.t -> unit
(** The answer of the worker to a question (its message:
    [{ qid, fields }]) *)

val is_tex_file : Jstr.t option -> bool
(** Whether a path is a TeX source, whose control sequences the engine
    knows *)

val tex_complete : (Cm.Completion.context -> Cm.Completion.result option Fut.or_error) lazy_t
(** Completion (complete.ml): the control sequences the engine has at the
    cursor, the arguments of \begin, \ref, \cite, \usepackage... *)

val hint_at : Cm.State.t -> Hints.target option -> Hints.hint option Fut.or_error
(** The hint of the control sequence or environment at a target of an
    editor state (hints.ml), from where the engine has it defined (without
    an engine, as LaTeX does) *)

val can_go_back : unit -> bool
(** Whether there are places before jumps to definitions to go back to *)

val go_to_definition : int option -> unit Fut.t
(** Go to the definition of the control sequence at a position (by default
    the cursor's; F12, Alt+.), as the engine knows it: in a file of the
    project, or shown from the distribution *)

val go_back : unit -> bool
(** Back from the last jump (Alt+,): whether there was one *)

val setup : unit -> unit
