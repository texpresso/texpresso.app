(** The panel in a corner (feedback.ml), its tabs: the chat of a shared
    project (app_chat.ml), feedback while in beta, AI assistance once
    enabled in the settings (assist.ml, also in the View menu). One button
    opens it, in the sidebar and in the header where the sidebar is hidden:
    it names the tabs and counts the messages of the chat not read. AI
    assistance: its tools (assist_tools.ml), the changes it makes, under
    review in the editor (review.ml), where the user is. *)

val review : Review.t option ref
(** The review of the changes of AI assistance, an extension of the editor
    (app_editor_view.ml); set at setup *)

val chat_unread : (unit -> int) ref
(** The messages of the chat not read (app_chat.ml) *)

val refresh_buttons : unit -> unit
(** The buttons that open the panel, again (the messages not read) *)

val blink_buttons : (unit -> unit) ref
(** Those buttons blink: something happened in the panel, out of sight *)

val setup : unit -> unit
(** The panel and AI assistance set up ({!App.the_panel},
    {!App.the_assist}) *)
