#!/usr/bin/env bash
# The engine of the extension, in media/app/ (with media/view.js and
# media/extension.js, made by make -C ../ocaml vscode):
#
#   vscode/pack.sh [APP [BASE]]
#
# From APP (default: ../app; a deployment's: build/deploy/app/assets), the
# engine (dxetex-bin-jspi.js and .wasm; dluatex-bin-jspi.* too when a
# bundle has a LuaTeX format) and its bundles: those of APP's config.js,
# with its default one (the setting texpresso.bundle chooses), written to
# media/app/bundle.json, their addresses resolved against BASE (the
# address of APP, default: that of the deployment, its addresses being
# absolute). The formats of the bundles are made for that build of the
# engine: they go together. The bundles' files
# are read from where config.js says (CORS: any origin, see
# deploy/deploy.sh setup). From this tree: the engine's worker
# (ocaml-worker.js, as the view: make -C ../ocaml vscode), the page's
# scripts (vendor/opentype.module.js, vendor/pdfjs/), and the sources of
# minted (minted/, vendor/highlight/: the worker asks the page for those it
# needs), the usage table of completion (vendor/usage/usage.json) and the
# hints (vendor/hints/).
set -eu
HERE=$(cd "$(dirname "$0")" && pwd)
REPO=$(dirname "$HERE")
APP=$(cd "${1:-$REPO/app}" && pwd)
BASE=${2:-http://invalid/}
OUT=$HERE/media/app

[ -f "$HERE/media/view.js" ] || { echo "$0: make -C ocaml vscode first" >&2; exit 1; }
rm -rf "${OUT:?}"
mkdir -p "$OUT/vendor"
cp -L "$APP/dxetex-bin-jspi.js" "$APP/dxetex-bin-jspi.wasm" "$OUT/"
cp -L "$REPO/app/ocaml-worker.js" "$OUT/"
cp -L "$REPO/app/vendor/opentype.module.js" "$OUT/vendor/"
cp -rL "$REPO/app/vendor/pdfjs" "$REPO/app/vendor/highlight" "$OUT/vendor/"
# (the usage of commands, for the order of completion, and the hints of
# commands and packages: read by the extension)
mkdir -p "$OUT/vendor/usage" "$OUT/vendor/hints"
cp -L "$REPO/app/vendor/usage/usage.json" "$OUT/vendor/usage/"
cp -L "$REPO/app/vendor/hints/"*.json "$REPO/app/vendor/hints/hints.lst" "$OUT/vendor/hints/"
mkdir -p "$OUT/minted"
cp -L "$REPO/app/minted/lexers.json" "$REPO/app/minted/styles.json" "$OUT/minted/"

# The bundles, their addresses absolute (config.js resolves them against
# its own address: given BASE), and the default one
tmp=$(mktemp -d)
trap 'rm -rf "${tmp:?}"' EXIT
sed "s|import\.meta\.url|$(printf '%s' "${BASE%/}/config.js" | sed 's/[|&\\]/\\&/g' | sed "s/.*/'&'/")|g" "$APP/config.js" > "$tmp/config.mjs"
node --input-type=module -e "
const { BUNDLES, DEFAULT_BUNDLE } = await import('$tmp/config.mjs');
const bundles = [...BUNDLES.values()];
if (bundles.some(b => Object.values(b).some(v => typeof v === 'string' && v.startsWith('http://invalid/'))))
  throw new Error('the bundles have relative addresses: give BASE, the address of APP');
process.stdout.write(JSON.stringify({ default: DEFAULT_BUNDLE, bundles }, null, 1) + '\n');
" > "$OUT/bundle.json"
if grep -q '"luatexFormat": "' "$OUT/bundle.json"; then
  cp -L "$APP/dluatex-bin-jspi.js" "$APP/dluatex-bin-jspi.wasm" "$OUT/"
fi
echo "media/app: $(du -sh "$OUT" | cut -f1), bundles $(node -e "const j = require('$OUT/bundle.json'); console.log(j.bundles.map(b => b.name + (b.name === j.default ? ' (default)' : '')).join(', '))") from $APP"
