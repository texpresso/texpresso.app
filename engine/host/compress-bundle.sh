#!/bin/sh
# Brotli-compress the bundle for a static host serving the stored bytes
# with Content-Encoding: br.
#
# Usage: compress-bundle.sh [SRC [DST]]     (default: bundle bundle-br)
#
# DST gets every file of SRC under the same name: compressed when brotli
# makes it smaller, copied as is otherwise (already compressed formats,
# tiny files). Two lists next to DST say which is which, for uploading:
#   DST.br.lst    to serve with Content-Encoding: br
#   DST.raw.lst   to serve as is
# Files up to date in DST are skipped, so an interrupted run can resume.
#
# Upload with, e.g.:
#   rclone copy bundle-br r2:BUCKET/v1 --files-from bundle-br.br.lst \
#     --header-upload "Content-Encoding: br" --header-upload "Cache-Control: ..."
#   rclone copy bundle-br r2:BUCKET/v1 --files-from bundle-br.raw.lst \
#     --header-upload "Cache-Control: ..."

set -eu
SRC=${1:-bundle}
DST=${2:-bundle-br}
JOBS=$(nproc)

[ -d "$SRC" ] || { echo "$0: $SRC: not a directory" >&2; exit 1; }
mkdir -p "$DST"

# One worker per batch of files; prints "br|raw SIZE STORED NAME" per file
work='
set -eu
src=$1 dst=$2; shift 2
for f; do
  s=$src/$f d=$dst/$f
  if [ ! -e "$d" ] || [ "$s" -nt "$d" ]; then
    mkdir -p "$(dirname "$d")"
    case $f in
      *.pdf|*.png|*.jpg|*.jpeg|*.gif|*.gz|*.bz2|*.xz|*.zip|*.br|*.woff|*.woff2)
        cp -L "$s" "$d.tmp" ;;
      *)
        brotli -q 11 -c "$s" > "$d.tmp"
        # Not worth it: keep the original
        [ "$(stat -c %s "$d.tmp")" -lt "$(stat -L -c %s "$s")" ] || cp -L "$s" "$d.tmp" ;;
    esac
    touch -r "$s" "$d.tmp"
    mv -f "$d.tmp" "$d"
  fi
  size=$(stat -L -c %s "$s") stored=$(stat -c %s "$d")
  if [ "$stored" -lt "$size" ]; then echo "br $size $stored $f"; else echo "raw $size $stored $f"; fi
done
'

# Regular files and links to files; links to directories are not followed
# (the bundle may contain a link to itself)
(cd "$SRC" && find . \( -type f -o -xtype f \) -printf '%P\0') |
  xargs -0 -n 256 -P "$JOBS" sh -c "$work" sh "$SRC" "$DST" > "$DST.lst.tmp"

sed -n 's/^br [0-9]* [0-9]* //p' "$DST.lst.tmp" | LC_ALL=C sort > "$DST.br.lst"
sed -n 's/^raw [0-9]* [0-9]* //p' "$DST.lst.tmp" | LC_ALL=C sort > "$DST.raw.lst"
awk '{ n[$1]++; size += $2; stored += $3 }
     END { printf "%d compressed, %d as is; %.0f MB -> %.0f MB\n", n["br"], n["raw"], size / 1e6, stored / 1e6 }' "$DST.lst.tmp"
rm -f "$DST.lst.tmp"
