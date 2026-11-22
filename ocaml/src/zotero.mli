(** A bibliography of a project made from Zotero (a prototype): a library
    (the user's, or a group's), or one of its collections, exported as a
    .bib file of the project, made again when the library changes, for
    app_zotero.ml.

    The Web API of Zotero (api.zotero.org) answers any origin (CORS): the
    page asks it directly, with an API key the user made on zotero.org
    (Settings, Security, Create new private key: access to the library,
    read only), kept in this browser for all its projects. Its OAuth (1.0a)
    needs a secret, so a server: not here.

    The link of a project ([{ library, library_name, collection,
    collection_name, file, format, version }]) is kept with the project
    (Project.set_state ("zotero:" ^ id)). library: "users/ID" or
    "groups/ID"; collection: a key, or null (the whole library); format:
    "biblatex" or "bibtex"; version: the version of the library the file
    was made from (Last-Modified-Version), null before the first: asked
    again with If-Modified-Since-Version, an unchanged library answers 304,
    free.

    The entries are those of Zotero's own export (format=biblatex), but
    their keys: the Citation Key of the item when it has one (Zotero 8; set
    by Better BibTeX), else a "Citation Key: KEY" line of its Extra (Better
    BibTeX before), else the key of the export (author_title_year). *)

(** {1 The account} *)

val connect : Jstr.t -> Jstr.t Fut.or_error
(** [connect key]: the API key checked, then kept: the name of its user. *)

val connected : unit -> bool Fut.or_error

val username : unit -> Jstr.t option Fut.or_error

val disconnect : unit -> unit Fut.or_error
(** Forget the key. *)

(** {1 Libraries} *)

type library = { lib : Jstr.t;  (** "users/ID", "groups/ID" *) name : Jstr.t }

val libraries : unit -> library list Fut.or_error
(** The user's library, then the groups the key reaches. *)

type collection = { key : Jstr.t; path : Jstr.t  (** "Parent / Child" *) }

val collections : Jstr.t -> collection list Fut.or_error
(** [collections lib], sorted by path. *)

(** {1 The bibliography of a project} *)

type link = {
  library : Jstr.t;
  library_name : Jstr.t;
  collection : Jstr.t option;
  collection_name : Jstr.t option;
  file : Jstr.t;  (** in the project: "references.bib" *)
  format : Jstr.t;  (** "biblatex" or "bibtex" *)
  version : int option;
}

val link_of_json : Json_value.t -> link option
val link_to_json : link -> Json_value.t

val where : link -> Jstr.t
(** "My Library", "Group / Collection", in sentences. *)

type export = { text : Jstr.t; entries : int; version : int }

val export : ?force:bool -> link -> export option Fut.or_error
(** The .bib of the link, or None when the library has not changed since
    link.version (unless force). *)

(**/**)

val rekey : entry:Jstr.t -> data:Json_value.t -> Jstr.t
(** The entry with the citation key of the item's data (see above); for the
    tests. *)
