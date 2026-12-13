# xdvipdfmx

The PDF export: the XDV of the engine to a PDF, as `xdvipdfmx` does after
XeTeX. A program of its own (`build/driver/<profile>/xdvipdfmx.{js,wasm}`,
and `xdvipdfmx.exe` natively), not part of the engine: its `pdf_io` is the
full one, while `src/dpx` is the engine's own, modified subset (images
for the layout), and the two cannot be linked together.

From the Tectonic project (MIT license for Tectonic's parts; dvipdfmx
itself is GPL-2.0-or-later, see the headers of the files):

- `dvipdfmx.c`, `xdvipdfmx_bindings.h`: crate `tectonic_engine_xdvipdfmx`
  0.4.4, unchanged;
- `pdf_io/`: crate `tectonic_pdf_io` 0.5.3 (dvipdfmx of TeX Live 2022, as adapted
  by Tectonic: no external programs, I/O through the bridge), brought up
  to upstream dvipdfm-x 20260404 (TeX Live's `texk/dvipdfm-x` at
  71911d456, 2026-11-05): the changes since TeX Live 2022 (upstream
  3eb58b12c) ported in Tectonic's style (`dpx_warning`, `_tt_abort`,
  `ttstub_*` and `tt_get_*` I/O). Not ported, as Tectonic has no use for
  them: pTeX/JFM support, running external programs (`dpxfile.c`),
  the local time zone in dates (`dpx_util_format_asn_date` keeps UTC
  from `SOURCE_DATE_EPOCH`), and the file names in the hash of the font
  subset tags (only the count is hashed). With one change in
  `dpx-pdfximage.c` (marked "texpresso"): an image that cannot
  be read or included (PostScript ones: there is no Ghostscript) is left
  out with a warning, as in dvipdfmx's compatibility mode, instead of
  stopping the export;
- `bridge/`: the C side of `tectonic_bridge_core` 0.5.3 (`support.c` and
  its headers) and the header of `tectonic_bridge_flate` 0.1.10, unchanged.

`host.c` implements the bridge on the files of the app (see its header):
the XDV and the PDF in memory, other files looked up as the engine does
(`Module.host` of `worker.js` in the browser; the working directory then
`../bundle` natively), and flate with zlib (as upstream, a data error at
the end of a stream keeps what was decoded). The XDV of the page has no
postamble (the engine waits for edits instead of ending the run):
`complete_xdv` adds it.

Natively, for tests: `xdvipdfmx.exe IN.xdv OUT.pdf` (`SOURCE_DATE_EPOCH`
for the dates of the PDF).
