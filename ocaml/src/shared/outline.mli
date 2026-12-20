(** The outline of the document (the outline pane, app_outline.ml): its
    parts, chapters, sections... and the frames of a beamer presentation,
    as TeX ran them, from the macro calls of the input clock (tags.ml: the
    calls, (parent, tag)). Each call of a sectioning command made in a file
    of the project is there, in the order TeX made them: not those in
    comments, [\iffalse]... or files not read; the files read with [\input]
    or [\include] where they are read.

    A call made in the body of a macro of the project ([\section] in the
    definition of [\mysection]) is shown at the call of that macro: its
    tag, the place of its definition, is before that of the call, while a
    call read in the text (of a file [\input]) comes after the call of its
    parent. The commands of the distribution have no calls in the project:
    a [\section*] of [\tableofcontents] is not there. *)

type entry = {
  level : int;      (** its depth: part 0, chapter 1... frame 7 *)
  kind : string;    (** the name of the sectioning command, or "frame" *)
  file : Jstr.t;
  line : int;       (** from 1 *)
  column : int;     (** in code points, from 0 *)
  mutable title : Jstr.t;
}

(** The state of the scan, kept between runs (the calls scanned). *)
type t

val create : unit -> t

(** [entries t tags text_of]: the entries, in order. text_of path: the
    text of a file of the project as the engine read it, or None (see
    tags.ml). *)
val entries : t -> Tags.t -> (Jstr.t -> Source_text.t option) -> entry list

(** As {!entries}, the scan stopped when [stop ()] (asked from time to time):
    None then, the next call goes on from there (the scan of a long
    document, in slices) *)
val entries_within : t -> Tags.t -> (Jstr.t -> Source_text.t option) -> stop:(unit -> bool) -> entry list option
