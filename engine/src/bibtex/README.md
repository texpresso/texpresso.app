# BibTeX

`bibtex.c` and `bibtex_bindings.h` are BibTeX 0.99d as translated to C by
the Tectonic project (crate `tectonic_engine_bibtex` 0.1.5, the last one
all in C; MIT license, copyright the Tectonic Project), from TeX Live's
`bibtex.web` and `bibtex.ch`. Upstream BibTeX has not changed in behavior
since (0.99e, in 2025, only fixes its typeset documentation).

One change: `bibtex.c` includes `bibtex-bridge.h` instead of Tectonic's
core bridge. Its I/O is implemented by the frontend (`dmain.c`) on the
files of the run: BibTeX reads the `.aux` files TeX wrote, the `.bib`
files of the project and the styles of the bundle, and its `.bbl` and
`.blg` become files written as if by a previous pass. See "BibTeX" in
`dmain.c`.
