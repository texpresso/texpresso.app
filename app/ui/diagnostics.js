// Problems of a compilation, from the diagnostics of the engine and from its
// log: in OCaml, ocaml/src/diagnostics.ml (built into ../ocaml.js by
// make -C ocaml), whose exports are these.
import '../ocaml.js';

export const { parseDiagnostics, parseLog, collectProblems } = globalThis.texpresso_ocaml.diagnostics;
