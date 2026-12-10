(** Zotero for the projects (zotero.ml): the account in Settings ▸ Zotero
    (the API key, the libraries used, a copy of their items kept in this
    browser, brought up to date when the page opens and gets the focus
    back, once the typing pauses), and the entries of its items added to
    the .bib file of the document as they are cited: by the completion of
    \cite{, by Edit ▸ Insert citation…, by the button of an undefined
    citation in the problems, and Edit ▸ Add the missing citations. The
    .bib is that of the first \bibliography or \addbibresource of the
    sources, else references.bib; an entry whose key is in a .bib of the
    project already is not added. The entries added are recorded with the
    project (state "zotero-entries:ID": key → item, text added): Edit ▸
    Update the entries from Zotero replaces those whose item changed, and
    those edited in the .bib since once confirmed. *)

val is_connected : bool ref
(** As last known *)

val connected_or_settings : (unit -> unit) -> unit
(** [f ()] if connected, else Settings ▸ Zotero *)

val ask_citation : unit -> unit
(** Edit ▸ Insert citation… *)

val add_missing : unit -> unit
(** Edit ▸ Add the missing citations from Zotero *)

val update_entries : unit -> unit Fut.or_error
(** Edit ▸ Update the entries from Zotero *)

val setup : unit -> unit
