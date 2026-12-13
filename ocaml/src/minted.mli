(** latexminted, the Python executable of minted 3, in the worker
    (worker.ml).

    minted runs [latexminted COMMAND --timestamp TIME MD5] by
    [\ShellEscape] (restricted: latexminted is in shell_escape_commands).
    Everything goes through files: minted writes its request in
    _MD5.data.minted (a Python literal: a dict, or a list of them for
    [batch]), and inputs what latexminted writes:
    - config: _MD5.config.minted, the version and the cache path;
    - styledef: CACHE/STYLE.style.minted, the macros of a Pygments style;
    - highlight: CACHE/HASH.highlight.minted, the code formatted as
      Pygments' LatexFormatter does ([\PYG{k+kt}{int}]...);
    - batch: the two, for a list of requests (and clean);
    - errors and warnings: _MD5.message.minted.
    The engine (lio_system, driver/src/lio.c) reads the data file, calls
    run and writes the files returned, as outputs of TeX.

    The styles are those of Pygments (minted/styles.json, deploy/
    minted-data.py); the code is split into tokens by highlight.js
    (vendor/highlight, loaded when first needed), whose scopes are given
    the token types of Pygments. The result is cached by request.

    config also writes the index of the cache (_MD5.index.minted), which
    minted's default highlightmode (fastfirst) looks for: then each block
    is highlighted when it is met, instead of all of them in a batch at the
    end of the document, which would leave <MINTED> in their place until
    the next pass. *)

(** The places of a highlight in bytes, for the engine (lio_latexminted):
    the characters of the code at their offsets in the data file, code:
    (offset in the code, length, offset in the data file), and those of the
    text written at the characters of the code, text: (offset, length,
    offset in the code, exact) (not exact: an escape, the length 1 of its
    backslash). *)
type places = { code : (int * int * int) list; text : (int * int * int * bool) list }

(** A source missing for the run (minted/*.json, highlight.js, one of
    its languages: a path in the app): load it, then run again. *)
exception Need of string

(** [load path]: a source fetched (next to the app, or by the
    texpresso_load of the worker: see the VS Code extension), or noted as
    unavailable (a run then goes without it). *)
val load : string -> unit Fut.t

(** [run args data read_file]: args, the arguments of latexminted; data,
    the text of _MD5.data.minted (None if missing); read_file name, a file
    of the user, or None. The status and the files to write (name, text,
    the places of a highlight). Raises Need. *)
val run : Jstr.t array -> Jstr.t option -> (Jstr.t -> Jstr.t option) -> int * (Jstr.t * Jstr.t * places option) list
