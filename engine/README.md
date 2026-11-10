# The engines of the app

The driver of the engines in the app: `src/rmain.c` (with `lio.c` and
`lkpse.c` for LuaTeX, `extractbb.c` for the sizes of images), which runs the
engines of the submodule `../engines` (texpresso-engines) in the worker of
the app, with BibTeX (`src/bibtex`, between the passes); and xdvipdfmx
(`src/xdvipdfmx`), the PDF export. See [doc/RETCON.md](doc/RETCON.md), and
the Makefile for how they are built (`make`, `make format`).

For TeX's terms, see [doc/TeX-savvy.md](doc/TeX-savvy.md).
