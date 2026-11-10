// Completion and definitions from the engine: ocaml/src/complete.ml
import * as cm from '../vendor/codemirror/codemirror.js';
import '../ocaml.js';
globalThis.texpresso_ocaml.codemirror(cm);
export const { QUERY, argumentContext, openEnvironment, inMath, previousCommand, texCompletion, fromBytes, definitionAt }
    = globalThis.texpresso_ocaml.complete;
