#!/bin/sh
# Brotli-compress the bundle for a static host serving the stored bytes
# with Content-Encoding: br.
#
# Usage: compress-bundle.sh [SRC [DST]]     (default: bundle bundle-br)
#
# DST gets every file of SRC under the same name (but see HASHED): compressed when brotli
# makes it smaller, copied as is otherwise (already compressed formats,
# tiny files). Two lists next to DST say which is which, for uploading:
#   DST.br.lst    to serve with Content-Encoding: br
#   DST.raw.lst   to serve as is
# Files up to date in DST are skipped, so an interrupted run can resume.
#
# HASHED=1: each file of DST starts with the sha256 of the original, on a
# line (64 hex digits, \n), and is named FILE~h; the app checks and removes
# the line (the list says ~h, see bundle-lists.py).
#
# COMPRESS=none: no file is compressed, all are copied as is (DST.br.lst
# is empty), for a host that cannot serve stored brotli. COMPRESS=all:
# every file is compressed, even when brotli does not make it smaller
# (DST.raw.lst is empty), for a host serving all with Content-Encoding: br.
#
# FILES: a file naming, one per line, the files of SRC to compress, instead
# of all (deploy.sh: those a bundle does not share with earlier ones).
#
# Upload with upload-bundle.sh, or e.g.:
#   rclone copy bundle-br r2:BUCKET/files/NAME --files-from bundle-br.br.lst \
#     --header-upload "Content-Encoding: br" --header-upload "Cache-Control: ..."
#   rclone copy bundle-br r2:BUCKET/files/NAME --files-from bundle-br.raw.lst \
#     --header-upload "Cache-Control: ..."

set -eu
SRC=${1:-bundle}
DST=${2:-bundle-br}
JOBS=$(nproc)
export HASHED=${HASHED:-} COMPRESS=${COMPRESS:-br}

[ -d "$SRC" ] || { echo "$0: $SRC: not a directory" >&2; exit 1; }
mkdir -p "$DST"

# One worker per batch of files; prints "br|raw SIZE STORED NAME" per file
work='
set -eu
src=$1 dst=$2; shift 2
for f; do
  n=$f${HASHED:+\~h}
  s=$src/$f d=$dst/$n
  if [ ! -e "$d" ] || [ "$s" -nt "$d" ]; then
    mkdir -p "$(dirname "$d")"
    # What is served, before compression
    if [ -n "$HASHED" ]; then
      { sha256sum < "$s" | cut -c1-64; cat "$s"; } > "$d.src"
    else
      cp -L "$s" "$d.src"
    fi
    case $COMPRESS:$f in
      none:*) mv -f "$d.src" "$d.tmp" ;;
      all:*) brotli -q 11 -c "$d.src" > "$d.tmp"; rm -f "$d.src" ;;
      *.pdf|*.png|*.jpg|*.jpeg|*.gif|*.gz|*.bz2|*.xz|*.zip|*.br|*.woff|*.woff2)
        mv -f "$d.src" "$d.tmp" ;;
      *)
        brotli -q 11 -c "$d.src" > "$d.tmp"
        # Not worth it: keep the original
        if [ "$(stat -c %s "$d.tmp")" -lt "$(stat -c %s "$d.src")" ]; then rm -f "$d.src"; else mv -f "$d.src" "$d.tmp"; fi ;;
    esac
    touch -r "$s" "$d.tmp"
    mv -f "$d.tmp" "$d"
  fi
  size=$(stat -L -c %s "$s") stored=$(stat -c %s "$d")
  # Compressed when smaller than what is served (with the hash line)
  served=$size; [ -z "$HASHED" ] || served=$((size + 65))
  case $COMPRESS in
    all) echo "br $size $stored $n" ;;
    none) echo "raw $size $stored $n" ;;
    *) if [ "$stored" -lt "$served" ]; then echo "br $size $stored $n"; else echo "raw $size $stored $n"; fi ;;
  esac
done
'

# Regular files and links to files; links to directories are not followed
# (the bundle may contain a link to itself)
names() {
  if [ -n "${FILES:-}" ]; then tr '\n' '\0' < "$FILES"
  else (cd "$SRC" && find . \( -type f -o -xtype f \) -printf '%P\0'); fi
}
names |
  xargs -0 -n 256 -P "$JOBS" sh -c "$work" sh "$SRC" "$DST" > "$DST.lst.tmp"

sed -n 's/^br [0-9]* [0-9]* //p' "$DST.lst.tmp" | LC_ALL=C sort > "$DST.br.lst"
sed -n 's/^raw [0-9]* [0-9]* //p' "$DST.lst.tmp" | LC_ALL=C sort > "$DST.raw.lst"
awk '{ n[$1]++; size += $2; stored += $3 }
     END { printf "%d compressed, %d as is; %.0f MB -> %.0f MB\n", n["br"], n["raw"], size / 1e6, stored / 1e6 }' "$DST.lst.tmp"
rm -f "$DST.lst.tmp"
