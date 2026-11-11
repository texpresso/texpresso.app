#!/bin/sh
# The LuaTeX format of a bundle, and the caches of luaotfload made with it,
# for the app (see engine/doc/RETCON.md, "The LuaTeX engine").
#
# Usage: deploy/luatex-format.sh ENGINE_BUILD BUNDLE_DIR SAMPLE.tex WORK_DIR
#
# ENGINE_BUILD has dluatex-bin.exe and dluatex-node.js (engine/retcon.mk).
# WORK_DIR gets texpresso.fmt and luatex-cache.tar, the files of
# luatex-cache/ the app gives the engine before those of the bundle:
#   - the database of the fonts of luaotfload (names/*.lua.gz), made by the
#     native engine: its scan of every font of the bundle needs more memory
#     than wasm32 has. A .lua.gz is Lua source, the same for both
#   - the caches of the fonts SAMPLE.tex uses (fonts/otl/*.luc), made by
#     the wasm engine (node): Lua bytecode depends on the size of size_t,
#     and the format holds some too, so it is made by node as well.
#   - if the bundle has luatexja, the caches of deploy/luatex-ja.tex: those
#     of luatexja (luatexja/*.luc) and of its fonts, made the same way; and
#     if it has ctex, those of deploy/luatex-zh.tex (its Fandol fonts).
# The other fonts are cached by the app as it runs, for its session.

set -eu
[ $# -eq 4 ] || { sed -n '2,/^$/s/^# \{0,1\}//p' "$0" >&2; exit 2; }
E=$(cd "$1" && pwd); BDIR=$(cd "$2" && pwd); SAMPLE=$(realpath "$3"); W=$4
for f in dluatex-bin.exe dluatex-node.js dluatex-node.wasm; do
  [ -f "$E/$f" ] || { echo "$0: $E/$f missing: build the LuaTeX engine (LUATEX_native, LUATEX_wasm)" >&2; exit 1; }
done
NODE="node --stack-size=8000"
CACHE=luatex-cache/luatex-cache/generic

rm -rf "$W"; mkdir -p "$W"; W=$(cd "$W" && pwd)
# The engine looks up files in its working directory, then in ../bundle
ln -s "$BDIR" "$W/bundle"
mkdir -p "$W/native" "$W/wasm" "$W/tree"
cp "$SAMPLE" "$W/native/sample.tex"; cp "$SAMPLE" "$W/wasm/sample.tex"
# The samples of luatexja: NAME, the package the bundle needs for it
SAMPLES=
for s in ja:luatexja zh:ctex; do
  [ -f "$BDIR/${s#*:}.sty" ] || continue
  SAMPLES="$SAMPLES ${s%%:*}"
  cp "$(dirname "$0")/luatex-${s%%:*}.tex" "$W/wasm/${s%%:*}.tex"
done

# step DIR LOG COMMAND...: in DIR, its output in LOG; the end of it if it fails
step() {
  dir=$1 log=$2; shift 2
  (cd "$dir" && "$@") > "$dir/$log" 2>&1 ||
    { tail -20 "$dir/$log"; echo "$0: failed, see $dir/$log" >&2; exit 1; }
}
# The document finished: the outputs were saved
finished() { grep -q '^# Done at step' "$1" || { tail -20 "$1"; echo "$0: $1: the document did not finish" >&2; exit 1; }; }

echo "LuaTeX format of $BDIR: the database of the fonts (native)"
step "$W/native" ini.log "$E/dluatex-bin.exe" texpresso.fmt
mkdir "$W/native/out"
step "$W/native" run.log env TEXPRESSO_OUTPUTS="$W/native/out" "$E/dluatex-bin.exe" texpresso.fmt sample.tex
finished "$W/native/run.log"
names=$(cd "$W/native/out" && ls | grep '^luatex-cache%2F.*%2Fnames%2F[^%]*\.lua\.gz\.[0-9]*$' || true)
[ -n "$names" ] || { echo "$0: luaotfload wrote no database of the fonts (see $W/native/run.log)" >&2; exit 1; }

echo "LuaTeX format of $BDIR: the format (wasm)"
step "$W/wasm" ini.log $NODE "$E/dluatex-node.js" texpresso.fmt
[ -s "$W/wasm/texpresso.fmt" ] || { echo "$0: no format made, see $W/wasm/ini.log" >&2; exit 1; }

# The outputs in OUT (NAME with / as %2F, .RUN), their last run, into DIR
put_outputs() {
  for f in $(cd "$1" && ls | sed -n 's/^\(luatex-cache%2F.*\)\.[0-9]*$/\1/p' | sort -u); do
    last=$(cd "$1" && ls | grep -F "$f." | sed "s/.*\.//" | sort -n | tail -1)
    path=$(printf '%s\n' "$f" | sed 's/%2F/\//g')
    case $path in */m_t_x_t_e_s_t.tmp) continue ;; esac
    mkdir -p "$2/$(dirname "$path")"
    cp "$1/$f.$last" "$2/$path"
  done
}
# The database, from the native run (its .luc.gz is native bytecode: not kept)
mkdir -p "$W/native/names"
put_outputs "$W/native/out" "$W/native/names"
mkdir -p "$W/tree/$CACHE/names" "$W/wasm/$CACHE/names"
for f in "$W/native/names/$CACHE/names"/*.lua.gz; do
  cp "$f" "$W/tree/$CACHE/names/"; cp "$f" "$W/wasm/$CACHE/names/"
done

echo "LuaTeX format of $BDIR: the caches of the fonts (wasm)"
mkdir "$W/wasm/out"
step "$W/wasm" run.log env TEXPRESSO_OUTPUTS="$W/wasm/out" $NODE "$E/dluatex-node.js" texpresso.fmt sample.tex
finished "$W/wasm/run.log"
put_outputs "$W/wasm/out" "$W/tree"
for s in $SAMPLES; do
  echo "LuaTeX format of $BDIR: the caches of luatexja, $s.tex (wasm)"
  mkdir "$W/wasm/out-$s"
  step "$W/wasm" "run-$s.log" env TEXPRESSO_OUTPUTS="$W/wasm/out-$s" $NODE "$E/dluatex-node.js" texpresso.fmt "$s.tex"
  finished "$W/wasm/run-$s.log"
  [ -n "$(cd "$W/wasm/out-$s" && ls | grep '^luatex-cache%2Fluatexja%2F.*\.luc\.')" ] ||
    { echo "$0: luatexja wrote no caches (see $W/wasm/run-$s.log)" >&2; exit 1; }
  put_outputs "$W/wasm/out-$s" "$W/tree"
done
# Each .lua of the caches needs its .luc, or luaotfload compiles it at every run
missing=$(cd "$W/tree" && find luatex-cache -name '*.lua' | while read -r f; do
  [ -f "${f%.lua}.luc" ] || echo "$f"; done)
[ -z "$missing" ] || { echo "$0: caches without their .luc: $missing" >&2; exit 1; }
# luaotfload reads the .luc of a cache when there is one: its .lua is not sent;
# nor the .lua.gz of luatexja, which reads it when there is no .luc
(cd "$W/tree" && find luatex-cache -name '*.lua' -exec rm {} +)
(cd "$W/tree" && find luatex-cache -name '*.lua.gz' ! -path '*/names/*' | while read -r f; do
  [ ! -f "${f%.lua.gz}.luc" ] || rm "$f"; done)

# The same archive from the same files: sorted, no dates nor owners
(cd "$W/tree" && find luatex-cache -type f | LC_ALL=C sort |
  tar --format=ustar --mtime=@0 --owner=0 --group=0 --numeric-owner -cf "$W/luatex-cache.tar" -T -)
mv "$W/wasm/texpresso.fmt" "$W/texpresso.fmt"
echo "LuaTeX format of $BDIR: $W/texpresso.fmt, $W/luatex-cache.tar ($(tar -tf "$W/luatex-cache.tar" | wc -l) files)"
