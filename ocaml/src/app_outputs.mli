(** Files written by TeX (.aux, .toc, .out...), listed under the files. As
    on disk, what TeX writes replaces the file, a file of the project too:
    TeX reads its version from then on, until the project's is edited. A
    file of the project TeX rewrote is marked in the files, with a button to
    take TeX's version.

    Kept files are saved with the project and given to the next session as
    if written by a previous pass: references and contents are right from
    the first pass. By default, those LaTeX reads back, and those of the
    project TeX rewrote (unless the project's was edited since: kept.over
    has the version TeX's replaced). Cleaning one runs again without it.
    The outputs and what is kept are App's ({!App.outputs},
    {!App.kept}). *)

val rewritten : Jstr.t -> bool
(** Whether TeX's version of a file of the project differs from it *)

val output_seeds : unit -> (Jstr.t * Brr.Tarray.uint8) list
(** The files kept, for the next run (path, bytes) *)

val got_outputs : all:bool -> put:(Jstr.t * Brr.Tarray.uint8) list -> remove:Jstr.t list -> unit
(** The files TeX wrote, from the worker: those written and removed since
    the last time (all: the others are gone) *)

val update_from_tex : Jstr.t -> unit
(** TeX's version of a file taken into the project *)

val forget_auxiliary : unit -> unit
(** The auxiliary files (.aux, .toc... those kept by default) forgotten:
    the next run starts without them. *)

val setup : unit -> unit
