// Edits: the edits of the texts sent to the engine, to move the places of
// the clock (ocaml/src/tags.ml) read in a text before them to the text now: in
// OCaml, ocaml/src/edits.ml (built into ../ocaml.js by make -C ocaml), whose
// export this is.
import '../ocaml.js';

export const { Edits } = globalThis.texpresso_ocaml.edits;
