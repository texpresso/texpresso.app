(** The panel in a corner (feedback.ml), its tabs: feedback, while in beta,
    in the sidebar and in the header where the sidebar is hidden; AI
    assistance once enabled in the settings (assist.ml), in the sidebar and
    the View menu: its tools (assist_tools.ml), the changes it makes, under
    review in the editor (review.ml), where the user is. *)

val review : Review.t option ref
(** The review of the changes of AI assistance, an extension of the editor
    (app_editor_view.ml); set at setup *)

val setup : unit -> unit
(** The panel and AI assistance set up ({!App.the_panel},
    {!App.the_assist}) *)
