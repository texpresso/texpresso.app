// XDV and DVI files: in OCaml, ocaml/src/xdv.ml (built into ../ocaml.js by
// make -C ocaml), whose exports these are.
import '../ocaml.js';

export const { stripTags, unitInBp } = globalThis.texpresso_ocaml.xdv;
