#!/bin/sh
# Upload the brotli copy of the bundle made by compress-bundle.sh.
#
# Usage: upload-bundle.sh DEST [URL [ORIGIN]]
#   DEST    rclone destination, e.g. r2:texpresso-data/files/tt2026/v1
#   URL     public address of DEST, e.g. https://data.example.com/files/tt2026/v1:
#           checks that a few files come back as the engine expects them
#   ORIGIN  origin of the app, e.g. https://texpresso.example.com:
#           also checks the CORS header the bundle needs when it is on
#           another host
#
# BUNDLE (default bundle-br) is the directory written by compress-bundle.sh,
# with its lists BUNDLE.br.lst and BUNDLE.raw.lst: the files uploaded.
# Other rclone options go in its environment variables, e.g.
# RCLONE_DRY_RUN=true.
#
# Exit status: 0 uploaded and checked; 1 the upload failed or is
# incomplete; 3 uploaded, but what URL serves is not as expected.
#
# Files are immutable: upload a changed bundle under a new name rather than
# over the old one, so that caches never mix versions.

set -eu
[ $# -ge 1 ] || { sed -n '2,/^$/s/^# \{0,1\}//p' "$0" >&2; exit 2; }
DEST=$1 URL=${2:-} ORIGIN=${3:-}
BUNDLE=${BUNDLE:-bundle-br}
CACHE='Cache-Control: public, max-age=31536000, immutable'

for f in "$BUNDLE.br.lst" "$BUNDLE.raw.lst"; do
  [ -f "$f" ] || { echo "$0: $f missing: run compress-bundle.sh first" >&2; exit 1; }
done
command -v rclone > /dev/null || { echo "$0: rclone not found" >&2; exit 1; }

# One listing of DEST (names and sizes) says what is missing: rclone copy
# would otherwise compare every file, with a request per file on R2.
# FILE SIZE lines, sorted
remote() {
  # A failure must stop here: an empty listing would upload everything again.
  # A folder without files yet is "not found"
  if ! rclone lsf -R --files-only --format ps --separator ' ' --s3-no-check-bucket "$DEST" > "$tmp/listing" 2> "$tmp/error"; then
    grep -q 'directory not found' "$tmp/error" || { cat "$tmp/error" >&2; echo "$0: cannot list $DEST" >&2; exit 1; }
    : > "$tmp/listing"
  fi
  LC_ALL=C sort "$tmp/listing"
}
local_sizes() {
  cat "$BUNDLE.br.lst" "$BUNDLE.raw.lst" | tr '\n' '\0' |
    (cd "$BUNDLE" && xargs -0 -r stat -L -c '%n %s') | LC_ALL=C sort
}
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
local_sizes > "$tmp/local"

echo "== listing $DEST"
remote > "$tmp/remote" || exit 1
# Missing, or of another size (an upload cut short)
LC_ALL=C comm -23 "$tmp/local" "$tmp/remote" | cut -d' ' -f1 > "$tmp/todo"
echo "$(wc -l < "$tmp/remote") files there, $(wc -l < "$tmp/todo") to upload"

copy() {
  list=$1; shift
  LC_ALL=C sort "$list" | LC_ALL=C comm -12 - "$tmp/todo" > "$tmp/part"
  [ -s "$tmp/part" ] || return 0
  echo "== $(wc -l < "$tmp/part") files of $list"
  # The bucket exists: do not try to create it, which a token for objects
  # only may not do. What to upload is known: no comparison
  rclone copy "$BUNDLE" "$DEST" --files-from-raw "$tmp/part" --s3-no-check-bucket --no-check-dest \
    --transfers 64 --progress --header-upload "$CACHE" "$@"
}
if [ -s "$tmp/todo" ]; then
  LC_ALL=C sort -o "$tmp/todo" "$tmp/todo"
  copy "$BUNDLE.br.lst" --header-upload 'Content-Encoding: br'
  copy "$BUNDLE.raw.lst"

  echo "== checking the upload"
  remote > "$tmp/remote" || exit 1
  LC_ALL=C comm -23 "$tmp/local" "$tmp/remote" > "$tmp/left"
  if [ -s "$tmp/left" ]; then
    echo "$0: $(wc -l < "$tmp/left") files missing or of another size in $DEST, e.g. $(head -1 "$tmp/left"): run again" >&2
    exit 1
  fi
  echo "ok"
fi

[ -n "$URL" ] || exit 0

# What a browser gets: the original bytes, brotli-encoded or not
echo "== checking $URL"
fail=0
probe() {
  file=$1 encoding=$2 ok=1
  url=$URL/$file
  headers=$(curl -sf -o /dev/null -D - -H 'Accept-Encoding: br' ${ORIGIN:+-H "Origin: $ORIGIN"} "$url") ||
    { echo "FAIL $file: not found"; fail=1; return 0; }
  got=$(printf '%s\n' "$headers" | tr -d '\r' | sed -n 's/^[Cc]ontent-[Ee]ncoding: *//p')
  [ "$got" = "$encoding" ] || { echo "FAIL $file: Content-Encoding '${got}', expected '$encoding'"; ok=0; }
  if [ -n "$ORIGIN" ] && ! printf '%s\n' "$headers" | grep -qi '^access-control-allow-origin: *\(\*\|'"$ORIGIN"'\)'; then
    echo "FAIL $file: no Access-Control-Allow-Origin for $ORIGIN"; ok=0
  fi
  original=$(mktemp)
  if [ "$encoding" = br ]; then brotli -dc "$BUNDLE/$file" > "$original"; else cp "$BUNDLE/$file" "$original"; fi
  curl -sf --compressed "$url" | cmp -s - "$original" ||
    { echo "FAIL $file: contents differ from the original"; ok=0; }
  rm -f "$original"
  if [ $ok = 1 ]; then echo "ok   $file"; else fail=1; fi
}
# Stored as FILE or FILE~h (compress-bundle.sh)
for file in article.cls amsmath.sty cmr10.tfm "$(sed -n 1p "$BUNDLE.br.lst")"; do
  for stored in "$file" "$file~h"; do
    grep -qxF "$stored" "$BUNDLE.br.lst" && probe "$stored" br
  done
done
raw=$(sed -n 1p "$BUNDLE.raw.lst")
[ -z "$raw" ] || probe "$raw" ''
[ $fail = 0 ] || exit 3
