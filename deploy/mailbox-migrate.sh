#!/bin/sh
# Export the mailbox of a deployment (its rooms and their entries, in the
# D1 database DATABASE_NAME of CONF) for a server of its own, mailboxd.py:
#
#   mailbox-migrate.sh [-l] CONF FILE.sql
#   python3 mailboxd.py --db mailbox.db --import FILE.sql     (on the server)
#
# Make the mailbox read-only first (MAILBOX_READONLY=1 in CONF, then
# deploy.sh CONF app), so that nothing is written after the export; the
# steps are in MAILBOX.md.
#
# -l: the local database of `wrangler dev` (in OUT/app, see db.sh).

set -eu
usage() { sed -n '2,/^$/s/^# \{0,1\}//p' "$0" >&2; exit 2; }
WHERE=--remote
while getopts l opt; do
  case $opt in l) WHERE=--local ;; *) usage ;; esac
done
shift $((OPTIND - 1))
[ $# -eq 2 ] || usage

REPO=$(cd "$(dirname "$0")/.." && pwd)
CONF=$1
case $2 in /*) FILE=$2 ;; *) FILE=$(pwd)/$2 ;; esac
[ -f "$CONF" ] || { echo "$0: $CONF: no such file" >&2; exit 1; }
CONF_DIR=$(cd "$(dirname "$CONF")" && pwd)
. "$CONF_DIR/$(basename "$CONF")"
: "${DATABASE_NAME:?DATABASE_NAME is not set in $CONF}"
WRANGLER=${WRANGLER:-npx --yes wrangler@4}
OUT=${OUT:-$REPO/build/deploy}

if [ "$WHERE" = --local ]; then
  [ -f "$OUT/app/wrangler.jsonc" ] || { echo "$0: no $OUT/app: BUILD_ONLY=1 deploy/deploy.sh $CONF app" >&2; exit 1; }
  cd "$OUT/app"
else
  cd "$REPO"
fi

[ "${MAILBOX_READONLY:-}" ] || [ "$WHERE" = --local ] ||
  echo "$0: warning: MAILBOX_READONLY is not set in $CONF: changes kept after this export will be lost" >&2
$WRANGLER d1 export "$DATABASE_NAME" "$WHERE" --no-schema \
  --table mailbox_rooms --table mailbox_log --output "$FILE"
echo "$FILE: $(grep -c '^INSERT INTO .\{0,1\}mailbox_rooms' "$FILE") rooms"
echo "Next: python3 mailboxd.py --db mailbox.db --import $(basename "$FILE")   (on the server, see MAILBOX.md)"
