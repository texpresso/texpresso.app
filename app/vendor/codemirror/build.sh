#!/bin/sh
# Rebuild codemirror.js, an ES module with the CodeMirror 6 packages used
# by the host page (see entry.js), with Yjs for collaboration, and vim.js,
# the Vim keys (vim-entry.js), loaded only when turned on. The code they
# share is in chunk-*.js. Requires npm.
set -e
cd -- "$(dirname "$0")"
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
cp entry.js vim-entry.js "$tmp/"
(cd "$tmp" &&
 npm install --silent --no-audit --no-fund codemirror @codemirror/view @codemirror/state \
   @codemirror/commands @codemirror/language @codemirror/legacy-modes \
   @codemirror/search @codemirror/autocomplete @codemirror/lint @codemirror/theme-one-dark \
   yjs y-protocols y-codemirror.next y-indexeddb lib0 @replit/codemirror-vim esbuild &&
 npx esbuild codemirror=entry.js vim=vim-entry.js --bundle --splitting --format=esm --minify \
   --legal-comments=eof --chunk-names='chunk-[hash]' --outdir=out &&
 npm ls --depth=0 codemirror @codemirror/view @codemirror/state @codemirror/commands \
   @codemirror/language @codemirror/legacy-modes @codemirror/search @codemirror/autocomplete \
   @codemirror/lint @codemirror/theme-one-dark yjs y-protocols y-codemirror.next y-indexeddb lib0 \
   @replit/codemirror-vim | tail -n +2 > versions.txt)
rm -f chunk-*.js
cp "$tmp"/out/*.js "$tmp/versions.txt" .
cp "$tmp/node_modules/codemirror/LICENSE" LICENSE
for p in yjs y-protocols y-codemirror.next y-indexeddb lib0; do
  cp "$tmp/node_modules/$p/LICENSE" "LICENSE.$p"
done
cp "$tmp/node_modules/@replit/codemirror-vim/LICENSE" LICENSE.codemirror-vim
