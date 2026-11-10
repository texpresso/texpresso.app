// Type 1 fonts (PFB or PFA): encoding and glyph outlines: in OCaml,
// ocaml/src/type1.ml (built into ../ocaml.js by make -C ocaml), whose
// export this is.
import '../ocaml.js';

export const { parseType1 } = globalThis.texpresso_ocaml.type1;
