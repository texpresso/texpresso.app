// Who wrote what, in a shared file: ocaml/src/authors.ml
import * as cm from '../vendor/codemirror/codemirror.js';
import '../ocaml.js';
globalThis.texpresso_ocaml.codemirror(cm);
export const { authorship, refreshAuthors } = globalThis.texpresso_ocaml.authors;
