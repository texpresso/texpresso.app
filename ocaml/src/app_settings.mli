(** The settings (the ⚙ dialog): the theme, the keys of vim, the form that
    shows the settings and applies them at a change, the provider of AI
    assistance, the bundle and the engine of the project. Sets the hook
    change_engine of App. *)

val keys : Jv.t ref
(** The keys of the editor before its others: Vim's when turned on
    (vendor/codemirror/vim.js, loaded the first time; :w saves the edits) *)

val enable_ai : unit -> unit
(** AI assistance on or off, from the settings: its tab in the panel, its
    button in the sidebar *)

val show_settings : Jv.t -> unit
(** The dialog, a topic open (its name, or a falsy value) *)

val show_topic : string -> unit
(** The dialog, a topic open *)

val change_setting : Jv.t -> Jv.t -> unit
(** A setting (name, value) changed elsewhere (the main menu): as from the
    form *)

val change_bundle : Jv.t -> unit Fut.or_error
(** The project on another bundle (its name), if the user confirms: the
    page opens again with it *)

val setup : unit -> unit
