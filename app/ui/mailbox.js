// The mailbox of a shared project: ocaml/src/mailbox.ml
import * as cm from '../vendor/codemirror/codemirror.js';
import '../ocaml.js';
globalThis.texpresso_ocaml.codemirror(cm);
export const { Mailbox } = globalThis.texpresso_ocaml.mailbox;
