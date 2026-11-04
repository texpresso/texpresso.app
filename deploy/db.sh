#!/bin/sh
# Query the D1 database of a deployment (DATABASE_NAME of its
# configuration): the waitlist of the site, the feedback and the crash
# reports of the app.
#
# Usage: db.sh [-l] CONF QUERY [ARG]
#   count           how many subscribers, messages, crashes and kept rooms
#   subscribers     the addresses of the waitlist, oldest first
#   feedback [N]    the last N messages (default 50), newest first
#   conversations   the messages by browser (uid), with the e-mail it gave
#   crashes [N]     the N crashes seen by the most browsers (default 30)
#   crash TEXT      the reports of the crashes whose message has TEXT:
#                   stack, version, bundle, backend, browser
#   forget UID      delete the messages and crash reports of a browser
#                   (spam)
#   init            make the tables (site/schema.sql,
#                   app/cloudflare/schema.sql), as deploy.sh app does
#   sql 'SQL'       any statement
#
# -l: the local database of `wrangler dev` (in OUT/app, made by
# BUILD_ONLY=1 deploy.sh CONF app) rather than the deployed one.
# CONF is the configuration of deploy.sh; it sets CLOUDFLARE_API_TOKEN or
# wrangler is logged in.

set -eu
usage() { sed -n '2,/^$/s/^# \{0,1\}//p' "$0" >&2; exit 2; }
WHERE=--remote
while getopts l opt; do
  case $opt in l) WHERE=--local ;; *) usage ;; esac
done
shift $((OPTIND - 1))
[ $# -ge 2 ] || usage

REPO=$(cd "$(dirname "$0")/.." && pwd)
CONF=$1 QUERY=$2; shift 2
[ -f "$CONF" ] || { echo "$0: $CONF: no such file" >&2; exit 1; }
CONF_DIR=$(cd "$(dirname "$CONF")" && pwd)
. "$CONF_DIR/$(basename "$CONF")"
: "${DATABASE_NAME:?DATABASE_NAME is not set in $CONF}"
WRANGLER=${WRANGLER:-npx --yes wrangler@4}
OUT=${OUT:-$REPO/build/deploy}

# The local database is the one of the built Worker
if [ "$WHERE" = --local ]; then
  [ -f "$OUT/app/wrangler.jsonc" ] || { echo "$0: no $OUT/app: BUILD_ONLY=1 deploy/deploy.sh $CONF app" >&2; exit 1; }
  cd "$OUT/app"
else
  cd "$REPO"
fi

# Logged in with `wrangler login`, the first command after the access token
# expired fails ("invalid login"), and the next one works: whoami renews
# the token first, as in deploy.sh (its check of the logins)
[ "$WHERE" = --local ] || $WRANGLER whoami > /dev/null 2>&1 || true

run() { $WRANGLER d1 execute "$DATABASE_NAME" "$WHERE" --command "$1"; }
number() { case ${1:-x} in *[!0-9]*) echo "$0: $QUERY: not a number: $1" >&2; exit 2 ;; esac; }
quote() { printf "'%s'" "$(printf '%s' "$1" | sed "s/'/''/g")"; }

case $QUERY in
  count)
    run "SELECT (SELECT COUNT(*) FROM subscribers) AS subscribers,
                (SELECT COUNT(*) FROM feedback WHERE message <> '') AS messages,
                (SELECT COUNT(DISTINCT uid) FROM feedback) AS writers,
                (SELECT COUNT(DISTINCT signature) FROM crashes) AS crashes,
                (SELECT COALESCE(SUM(count), 0) FROM crashes) AS crash_reports" ;;
  subscribers)
    run "SELECT email, created_at FROM subscribers ORDER BY created_at" ;;
  feedback)
    n=${1:-50}; number "$n"
    run "SELECT created_at, name, email, message, version, bundle, country FROM feedback
         WHERE message <> '' ORDER BY created_at DESC LIMIT $n" ;;
  conversations)
    run "SELECT uid, created_at, message,
           (SELECT email FROM feedback c WHERE c.uid = f.uid AND email IS NOT NULL ORDER BY created_at DESC LIMIT 1) AS contact
         FROM feedback f WHERE message <> '' ORDER BY uid, created_at" ;;
  crashes)
    n=${1:-30}; number "$n"
    run "SELECT kind, message, COUNT(DISTINCT uid) AS browsers, SUM(count) AS times,
           MAX(last_at) AS last, MAX(version) AS version
         FROM crashes GROUP BY signature ORDER BY browsers DESC, times DESC LIMIT $n" ;;
  crash)
    [ $# -ge 1 ] || usage
    run "SELECT last_at, count, kind, message, version, bundle, backend, agent, stack FROM crashes
         WHERE message LIKE $(quote "%$1%") ORDER BY last_at DESC LIMIT 20" ;;
  forget)
    [ $# -ge 1 ] || usage
    case $1 in *[!A-Za-z0-9_-]*|'') echo "$0: forget: not a uid: $1" >&2; exit 2 ;; esac
    run "DELETE FROM feedback WHERE uid = '$1'; DELETE FROM crashes WHERE uid = '$1'" ;;
  init)
    for schema in "$REPO/site/schema.sql" "$REPO/app/cloudflare/schema.sql"; do
      $WRANGLER d1 execute "$DATABASE_NAME" "$WHERE" --file "$schema"
    done ;;
  sql)
    [ $# -ge 1 ] || usage
    run "$1" ;;
  *) usage ;;
esac
