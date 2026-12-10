(** Zotero, for the account of this browser (Settings ▸ Zotero): the
    libraries an API key reaches, and a copy of their items kept here, for
    app_zotero.ml to add their entries to the .bib files of the projects.

    The Web API of Zotero (api.zotero.org) answers any origin (CORS): the
    page asks it directly, with an API key the user made on zotero.org
    (Settings, Security, Create new private key: access to the library,
    read only), kept in this browser for all its projects (the state store
    of the projects, key "zotero"). Its OAuth (1.0a) needs a secret, so a
    server: not here.

    The copy of a library (state "zotero-library:LIB"; the list of them,
    "zotero-libraries") holds its version (Last-Modified-Version) and its
    top items, each with its BibTeX entry (format=bibtex: the app runs
    BibTeX, not Biber; biblatex reads it with backend=bibtex). Brought up
    to date with the items changed since that version (since=, and
    If-Modified-Since-Version: an unchanged library answers 304, free),
    less those deleted (/deleted) or moved to the trash (/items/trash)
    since.

    The key of an entry: the Citation Key of the item when it has one
    (Zotero 8; set by Better BibTeX), else a "Citation Key: KEY" line of
    its Extra (Better BibTeX before), else the key of Zotero's export
    (author_title_year). *)

(** {1 The account} *)

val connect : Jstr.t -> Jstr.t Fut.or_error
(** [connect key]: the API key checked, then kept: the name of its user. *)

val connected : unit -> bool Fut.or_error

val username : unit -> Jstr.t option Fut.or_error

val disconnect : unit -> unit Fut.or_error
(** Forget the key and the copies of the libraries. *)

type library = { lib : Jstr.t;  (** "users/ID", "groups/ID" *) name : Jstr.t }

val libraries : unit -> library list Fut.or_error
(** The user's library, then the groups the key reaches (asked). *)

val used : unit -> Jstr.t list option Fut.or_error
(** The libraries used (their lib), None: all. *)

val set_used : Jstr.t list option -> unit Fut.or_error

(** {1 The items} *)

type item = {
  ikey : Jstr.t;  (** of Zotero *)
  citekey : Jstr.t;
  title : Jstr.t;
  creators : Jstr.t;  (** "Smith, Jones et al." *)
  year : Jstr.t;
  entry : Jstr.t;  (** BibTeX, with citekey *)
  lib : Jstr.t;
  version : int;
}

val load : unit -> unit Fut.or_error
(** The copies kept, read once. *)

val update : unit -> int Fut.or_error
(** The copies of the libraries used brought up to date: the number of
    items changed (one update at a time: the same future meanwhile). *)

val items : unit -> item list
(** Those of the copies (load first). *)

val copies_now : unit -> (Jstr.t * Jstr.t * int * float) list
(** The copies: lib, name, number of items, when updated (ms). *)

val find : Jstr.t -> item option
(** The item of a citation key. *)

val search : Jstr.t -> item list
(** The items whose key, authors, title or year have all the words. *)

val with_key : Jstr.t -> Jstr.t -> Jstr.t
(** [with_key entry key]: the entry under another key *)

val key_of_entry : Jstr.t -> Jstr.t option
(** The key of a BibTeX entry: [@article{KEY,] *)

(**/**)

val rekey : entry:Jstr.t -> data:Json_value.t -> Jstr.t
(** The entry with the citation key of the item's data (see above); for the
    tests. *)
