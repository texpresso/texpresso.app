// SHA-256, synchronous, for the sync backend of the worker: in OCaml,
// ocaml/src/sha256.ml (built into ../ocaml.js by make -C ocaml), whose
// export this is.
import '../ocaml.js';

export const { sha256 } = globalThis.texpresso_ocaml.sha256;
