// TeX font metrics, the character widths: in OCaml, ocaml/src/tfm.ml
// (built into ../ocaml.js by make -C ocaml), whose export this is.
import '../ocaml.js';

export const { parseTfm } = globalThis.texpresso_ocaml.tfm;
