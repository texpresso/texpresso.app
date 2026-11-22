(** The hints on the commands, environments and packages, shown: in the
    completion (complete), the hover of the editor (app_editor_view) and
    the problems (app_problems). Their tables: Hint_tables (shared with the
    VS Code extension), included. *)

include module type of struct include Hint_tables end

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
