// The folder on disk a project is synced with: ocaml/src/folder.ml
import * as config from '../config.js';
import '../ocaml.js';
globalThis.texpresso_ocaml.config(config);
export const { folderSupported, folderPaths, upgradeFolderLink, FolderRemote } = globalThis.texpresso_ocaml.folder;
