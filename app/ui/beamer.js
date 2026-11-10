// Beamer documents: the frames of a source, for the outline of the editor:
// in OCaml, ocaml/src/beamer.ml (built into ../ocaml.js by make -C ocaml),
// whose exports these are.
import '../ocaml.js';

export const { isBeamer, frames } = globalThis.texpresso_ocaml.beamer;
