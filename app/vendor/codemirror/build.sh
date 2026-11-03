#!/bin/sh
# Rebuild codemirror.js, a single ES module with the CodeMirror 6 packages
# used by the host page (see entry.js), with Yjs for collaboration.
# Requires npm.
set -e
cd -- "$(dirname "$0")"
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
cp entry.js "$tmp/"
(cd "$tmp" &&
 npm install --silent --no-audit --no-fund codemirror @codemirror/view @codemirror/state \
   @codemirror/commands @codemirror/language @codemirror/legacy-modes \
   @codemirror/search @codemirror/autocomplete @codemirror/lint @codemirror/theme-one-dark \
   yjs y-protocols y-codemirror.next y-indexeddb lib0 esbuild &&
 npx esbuild entry.js --bundle --format=esm --minify --legal-comments=eof --outfile=codemirror.js &&
 npm ls --depth=0 codemirror @codemirror/view @codemirror/state @codemirror/commands \
   @codemirror/language @codemirror/legacy-modes @codemirror/search @codemirror/autocomplete \
   @codemirror/lint @codemirror/theme-one-dark yjs y-protocols y-codemirror.next y-indexeddb lib0 | tail -n +2 > versions.txt)
cp "$tmp/codemirror.js" "$tmp/versions.txt" .
cp "$tmp/node_modules/codemirror/LICENSE" LICENSE
for p in yjs y-protocols y-codemirror.next y-indexeddb lib0; do
  cp "$tmp/node_modules/$p/LICENSE" "LICENSE.$p"
done
