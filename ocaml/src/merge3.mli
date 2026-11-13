(* The three-way merge of a file synced with a remote (Sync: a folder or a
   cloud drive; Github: a repository), from what each side did to it since
   the base (the version both had at the last sync). Pure: the callers find
   the sides, compare the contents and do what is decided. *)

(* One side, against the base: changed (edited, created or removed), and
   present (absent: removed, or never there) *)
type side = { changed : bool; present : bool }

type action =
  | Nothing (* unchanged on both sides *)
  | Record (* the same on both sides now: the base becomes it *)
  | Take_there (* there's version (or removal) into the project *)
  | Take_here (* the project's version (or removal) to the remote *)
  | Conflict (* there's version into the project, the project's kept
                there as NAME.conflict.EXT *)

(* first: no base yet (the first sync of a link), where both versions
   differ the remote's is taken, or the project's when prefer_here; same:
   both sides hold the same contents (or are both absent) *)
val decide : first:bool -> prefer_here:bool -> here:side -> there:side -> same:bool -> action
