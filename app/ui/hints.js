// Hints on the commands, environments and packages: ocaml/src/hints.ml
import * as cm from '../vendor/codemirror/codemirror.js';
import '../ocaml.js';
globalThis.texpresso_ocaml.codemirror(cm);
export const { hintFor, symbols, providersOf, packageHint, hintElement, hintTargetAt, hoverHints } = globalThis.texpresso_ocaml.hints;
