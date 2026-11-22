(** The bibliography of the project from Zotero (zotero.ml), a prototype:
    the button Zotero… of the project's links (and File ▸ Sync with, and
    +), the API key asked for once, the library or collection and the file
    chosen; the file made again when the project opens, when the page gets
    the focus again (at most every 30 s) and on demand. *)

val start : Brr.Json.t -> unit
(** The link of the project, as stored (see {!Zotero}) *)

val linked : unit -> bool

val link_clicked : unit -> unit Fut.or_error
(** Link a library or collection (the button, the menu); linked: unlink. *)

val refresh : ?force:bool -> unit -> unit Fut.t
(** The file made again if the library changed (force: anyway) *)

val setup : unit -> unit
