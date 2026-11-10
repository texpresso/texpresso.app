// Archives: zip (made and read), tar, gzip: in OCaml, ocaml/src/zip.ml
// (built into ../ocaml.js by make -C ocaml), whose exports these are.
import '../ocaml.js';

export const { makeZip, readZip, isZip, readTar, archiveKind, readArchive, archiveBase } = globalThis.texpresso_ocaml.zip;
