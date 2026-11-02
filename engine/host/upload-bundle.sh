#!/bin/sh
# Upload the brotli copy of the bundle made by compress-bundle.sh.
#
# Usage: upload-bundle.sh DEST [URL [ORIGIN]]
#   DEST    rclone destination, e.g. r2:texpresso-bundle/v1
#   URL     public address of DEST, e.g. https://bundle.example.com/v1:
#           checks that a few files come back as the engine expects them
#   ORIGIN  origin of the app, e.g. https://texpresso.example.com:
#           also checks the CORS header the bundle needs when it is on
#           another host
#
# BUNDLE (default bundle-br) is the directory written by compress-bundle.sh,
# with its lists BUNDLE.br.lst and BUNDLE.raw.lst. Other rclone options go
# in its environment variables, e.g. RCLONE_DRY_RUN=true.
#
# Files are immutable: upload a changed bundle under a new prefix (v2...)
# rather than over the old one, so that caches never mix versions.

set -eu
[ $# -ge 1 ] || { sed -n '2,/^$/s/^# \{0,1\}//p' "$0" >&2; exit 2; }
DEST=$1 URL=${2:-} ORIGIN=${3:-}
BUNDLE=${BUNDLE:-bundle-br}
CACHE='Cache-Control: public, max-age=31536000, immutable'

for f in "$BUNDLE.br.lst" "$BUNDLE.raw.lst"; do
  [ -f "$f" ] || { echo "$0: $f missing: run compress-bundle.sh first" >&2; exit 1; }
done
command -v rclone > /dev/null || { echo "$0: rclone not found" >&2; exit 1; }

copy() {
  list=$1; shift
  echo "== $(wc -l < "$list") files from $list"
  # The bucket exists: do not try to create it, which a token for objects
  # only may not do
  rclone copy "$BUNDLE" "$DEST" --files-from-raw "$list" --s3-no-check-bucket \
    --transfers 64 --checkers 64 --progress --header-upload "$CACHE" "$@"
}
copy "$BUNDLE.br.lst" --header-upload 'Content-Encoding: br'
copy "$BUNDLE.raw.lst"

echo "== checking the upload"
for list in "$BUNDLE.br.lst" "$BUNDLE.raw.lst"; do
  rclone check "$BUNDLE" "$DEST" --files-from-raw "$list" --one-way --checkers 64
done

[ -n "$URL" ] || exit 0

# What a browser gets: the original bytes, brotli-encoded or not
echo "== checking $URL"
fail=0
probe() {
  file=$1 encoding=$2 ok=1
  headers=$(curl -sf -o /dev/null -D - -H 'Accept-Encoding: br' ${ORIGIN:+-H "Origin: $ORIGIN"} "$URL/$file") ||
    { echo "FAIL $file: not found"; fail=1; return 0; }
  got=$(printf '%s\n' "$headers" | tr -d '\r' | sed -n 's/^[Cc]ontent-[Ee]ncoding: *//p')
  [ "$got" = "$encoding" ] || { echo "FAIL $file: Content-Encoding '${got}', expected '$encoding'"; ok=0; }
  if [ -n "$ORIGIN" ] && ! printf '%s\n' "$headers" | grep -qi '^access-control-allow-origin: *\(\*\|'"$ORIGIN"'\)'; then
    echo "FAIL $file: no Access-Control-Allow-Origin for $ORIGIN"; ok=0
  fi
  original=$(mktemp)
  if [ "$encoding" = br ]; then brotli -dc "$BUNDLE/$file" > "$original"; else cp "$BUNDLE/$file" "$original"; fi
  curl -sf --compressed "$URL/$file" | cmp -s - "$original" ||
    { echo "FAIL $file: contents differ from the original"; ok=0; }
  rm -f "$original"
  if [ $ok = 1 ]; then echo "ok   $file"; else fail=1; fi
}
for file in article.cls amsmath.sty cmr10.tfm "$(sed -n 1p "$BUNDLE.br.lst")"; do
  grep -qxF "$file" "$BUNDLE.br.lst" && probe "$file" br
done
raw=$(sed -n 1p "$BUNDLE.raw.lst")
[ -z "$raw" ] || probe "$raw" ''
exit $fail
