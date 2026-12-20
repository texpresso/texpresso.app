#!/usr/bin/env bash
# The extension as a .vsix, to install in VS Code (Extensions: Install from
# VSIX...) or to publish:
#
#   vscode/release.sh [APP [BASE]]
#
# APP, BASE: those of pack.sh (default: a deployment's assets,
# build/deploy/app/assets, whose addresses are absolute: no BASE needed):
# the engine and its bundle. Built from this tree: make -C ocaml vscode
# (the view, the extension and the worker, release profile), then pack.sh.
# The package is made in build/vsix/CHECKOUT/ (build is shared by the
# worktrees) from a copy holding only what the extension needs: media/,
# the icon, the licence, MARKETPLACE.md as its README, CHANGELOG.md, and package.json
# without the settings of the tests. vsce from nixpkgs.
set -eu
HERE=$(cd "$(dirname "$0")" && pwd)
REPO=$(dirname "$HERE")
APP=${1:-$REPO/build/deploy/app/assets}
OUT=$REPO/build/vsix/$(basename "$REPO")
STAGE=$OUT/stage

make -C "$REPO/ocaml" vscode
"$HERE/pack.sh" "$APP" ${2:+"$2"}

rm -rf "${STAGE:?}"
mkdir -p "$STAGE"
cp -r "$HERE/media" "$STAGE/"
cp "$HERE/icon.png" "$HERE/LICENSE" "$STAGE/"
cp "$HERE/MARKETPLACE.md" "$STAGE/README.md"
cp "$HERE/CHANGELOG.md" "$STAGE/"
printf '**/*.map\n' > "$STAGE/.vscodeignore"
node -e '
const fs = require("fs");
const p = JSON.parse(fs.readFileSync(process.argv[1], "utf8"));
const props = p.contributes.configuration.properties;
for (const k of ["texpresso.testEdit", "texpresso.openOnStart"]) delete props[k];
if (Object.keys(props).length === 0) delete p.contributes.configuration;
p.license = "SEE LICENSE IN LICENSE";
p.icon = "icon.png";
p.homepage = "https://texpresso.app/";
fs.writeFileSync(process.argv[2], JSON.stringify(p, null, 2) + "\n");
' "$HERE/package.json" "$STAGE/package.json"

version=$(node -p 'require(process.argv[1]).version' "$STAGE/package.json")
# (one version with the app: X.Y.0 for the last tag release-X.Y)
tag=$(git -C "$REPO" describe --tags --match 'release-*' --abbrev=0)
if [ "$version" != "${tag#release-}.0" ]; then
  echo "$0: package.json has $version, the last release is $tag: give it ${tag#release-}.0" >&2
  exit 1
fi
vsix=$OUT/texpresso-$version.vsix
(cd "$STAGE" && nix run nixpkgs#vsce -- package --no-dependencies -o "$vsix")
echo "$vsix: $(du -h "$vsix" | cut -f1), engine and bundle from $APP"
