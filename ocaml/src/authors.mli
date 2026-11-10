(** Who wrote what, in a shared file: the text inserted by the other peers
    is underlined with their color. Yjs keeps the client that inserted each
    character, and the awareness of the peers tells whose client it is
    (the authors of collab.ml). A client lasts as long as the page: only
    what the peers wrote since they opened the project is marked, and
    nothing is stored. Used by the editor of a shared project. *)

val authorship : Jv.t -> Collab.shared -> (unit -> bool) -> Jv.t
(** [authorship ytext shared enabled]: the editor extension marking the text
    of the Y.Text [ytext] (of JavaScript) as [enabled ()] says. *)

val refresh_authors : Cm.View.t -> unit
(** Mark again (after [enabled ()] changed). *)
