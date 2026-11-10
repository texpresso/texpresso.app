(** The start of the main thread: the project opened (from the address, a
    link to a shared project, or the one used last), its bundle and engine;
    the settings of this browser applied to the page, crash reports. And
    the end of the setup: the welcome of a first visit, the start, an
    installable app, the links of the project to GitHub and to a folder. *)

val open_project : unit -> unit Fut.or_error
(** The project opened ({!App.the_project}), the outputs it keeps, its
    bundle and engine *)

val apply_settings : unit -> unit
(** The settings of this browser, applied to the page *)

val setup_crashes : unit -> unit
(** Crash reports (see crashes.ml), unless turned off in the settings *)

val start : unit -> unit Fut.or_error
(** The start: a shared project gets its files from its document, a new one
    from the example; the welcome, the sections rendered, the first file
    opened, the worker started *)

val links : unit -> unit Fut.or_error
(** The links of the project, to a GitHub repository and to a folder (on
    disk, or of Dropbox), restored; the main file, the run button *)
