// A project committed to a GitHub repository: ocaml/src/github.ml
import * as config from '../config.js';
import '../ocaml.js';
globalThis.texpresso_ocaml.config(config);
export const { githubAvailable, GitHubError, blobSha, GitHub, GitHubRepo } = globalThis.texpresso_ocaml.github;
