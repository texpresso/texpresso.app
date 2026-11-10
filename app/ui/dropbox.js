// A folder of Dropbox a project is synced with: ocaml/src/dropbox.ml
import * as config from '../config.js';
import '../ocaml.js';
globalThis.texpresso_ocaml.config(config);
export const { dropboxAvailable, DropboxError, Dropbox, dropboxPaths, DropboxRemote } = globalThis.texpresso_ocaml.dropbox;
