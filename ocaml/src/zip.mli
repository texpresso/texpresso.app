(** Archives, for the files pane (download of a project, import of an
    archive dropped or opened): zip, made and read (compressed with the
    browser's deflate), and read only: tar, gzipped or not, and a single
    gzipped file (arXiv's sources: a .tar.gz, or a .gz of the one .tex
    file, saved with these names or none).

    The asynchronous ones are futures of results, the error that of
    JavaScript. *)

(** Files: path, bytes. *)
type entries = (Jstr.t * Brr.Tarray.uint8) list

(** The zip of the files, dated [date] (a JavaScript Date, now by default). *)
val make_zip : ?date:Jv.t -> entries -> Brr.Blob.t Fut.or_error

(** The files of a zip. *)
val read_zip : Brr.Tarray.uint8 -> entries Fut.or_error

type kind = Zip | Tar | Gzip

(** [archive_kind name bytes]: what archive bytes named name are, if any. A
    zip only with its extension (a .docx is a zip too); tar and gzip with
    theirs, or with no extension (arXiv's downloads, saved as 2401.12345). *)
val archive_kind : Jstr.t -> Brr.Tarray.uint8 -> kind option

(** [read_archive name bytes]: the files of an archive (see archive_kind).
    A gzipped tar gives its files; a single gzipped file, itself: named as
    it was, or as the archive (a .tex if it looks like TeX). *)
val read_archive : Jstr.t -> Brr.Tarray.uint8 -> entries Fut.or_error

(** The name without its archive extension: "paper" for paper.tar.gz. *)
val archive_base : Jstr.t -> Jstr.t
