#!/bin/sh
# Query the D1 database of a deployment (DATABASE_NAME of its
# configuration): the waitlist of the site, the feedback and the crash
# reports of the app.
#
# Usage: db.sh [-l] CONF QUERY [ARG]
#   count           how many subscribers, messages, crashes and kept rooms
#   subscribers     the addresses of the waitlist, oldest first
#   feedback [-a | -s STATUS] [-1] [N]
#                   the last N messages (default 50), newest first: those
#                   still open, all (-a), or those of a status (-s), with
#                   the name and e-mail of their browser (uid), even given
#                   after them; a contact alone is listed only for a
#                   browser without messages; a line
#                   for each (its number, date, sender, version, status),
#                   then a line of the message (-1: one line each)
#   conversations [-a]
#                   the messages by browser (uid), oldest first, with the
#                   e-mail it gave and our answers (↳): those with
#                   messages still open, or all
#   reply [-o] ID TEXT
#                   answer the message ID: its browser shows TEXT in the
#                   feedback panel (read when the app opens, then twice a
#                   day), and the message is treated (done, the note
#                   "answered"), unless -o: it stays open
#   treat [-s STATUS] [-n NOTE] ID...
#                   mark messages (numbers, or ranges 12-15) as treated:
#                   status done, or another (later, wontfix, spam...),
#                   with a note; the contacts their browsers gave alone
#                   (a name or an e-mail) too
#   reopen ID...    mark messages open again, and those contacts
#   crashes [N]     the N crashes seen by the most browsers (default 30)
#   crash TEXT      the reports of the crashes whose message has TEXT:
#                   stack, version, bundle, backend, browser
#   forget UID      delete the messages, answers and crash reports of a browser
#                   (spam)
#   init            make the tables (SITE_DIR/schema.sql, if any,
#                   app/cloudflare/schema.sql), as deploy.sh app does
#   migrate         add the columns a database made before them lacks
#                   (deploy.sh app runs it too)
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
# The rows of a query, as JSON
rows() { $WRANGLER d1 execute "$DATABASE_NAME" "$WHERE" --json --command "$1"; }
# The rows of messages, dense (see FORMAT): rows | show MODE
show() { python3 -c "$FORMAT" "$@"; }
FORMAT='
import json, sys, os, shutil
mode = sys.argv[1]
results = json.load(sys.stdin)
rows = [r for res in results for r in (res.get("results") or [])]
tty = sys.stdout.isatty()
bold = (lambda s: "\033[1m" + s + "\033[0m") if tty else (lambda s: s)
dim = (lambda s: "\033[2m" + s + "\033[0m") if tty else (lambda s: s)
width = shutil.get_terminal_size((10**6, 24)).columns if tty else 10**6
def when(t): return (t or "")[:16].replace("T", " ")
def text(m): return " ".join((m or "").split())
def body(r): return text(r["message"]) or "(no message: the contact only)"
def status(r):
    if not r.get("status"): return ""
    s = "[" + r["status"] + (" " + when(r.get("status_at"))[:10] if r.get("status_at") else "")
    return s + (": " + text(r["note"]) if r.get("note") else "") + "]"
def who(r):
    name, email = r.get("name") or "", r.get("email") or ""
    return (name + (" <" + email + ">" if email else "")).strip() or "anonymous"
def cut(s, n): return s if len(s) <= n else s[:max(0, n - 1)] + "…"
uid = None
for r in rows:
    head = "#%s" % r["id"]
    if r.get("reply"):
        print("   ", dim("↳ answered " + when(r["created_at"]) + (" (#%s)" % r["feedback_id"] if r.get("feedback_id") else "")))
        print("   ", body(r))
        continue
    if mode == "lines":
        rest = "%s %s: %s" % (when(r["created_at"]), who(r), body(r))
        st = status(r)
        print(bold(head), cut(rest + (" " + st if st else ""), width - len(head) - 1))
        continue
    if mode == "conversations" and r["uid"] != uid:
        uid = r["uid"]
        c = who(r)
        print(bold("== " + uid + ("" if c == "anonymous" else " " + c)))
    fields = [when(r["created_at"])]
    if mode != "conversations": fields.append(who(r))
    fields += [r.get("country") or "", " ".join(x for x in (r.get("version"), r.get("bundle")) if x), status(r)]
    print(bold(head), dim("  ".join(f for f in fields if f)))
    print("   ", body(r))
'
# The numbers of messages, from ID... (12 or 12-15): an SQL condition
ids() {
  cond=
  for a in "$@"; do
    case $a in
      *[!0-9-]*|-*|*-|*-*-*|'') echo "$0: $QUERY: not a number or a range: $a" >&2; exit 2 ;;
      *-*) c="id BETWEEN ${a%-*} AND ${a#*-}" ;;
      *) c="id = $a" ;;
    esac
    cond=${cond:+$cond OR }$c
  done
  [ -n "$cond" ] || usage
  echo "($cond)"
}
# The columns added since the tables were first made: name and type
COLUMNS='feedback status TEXT
feedback status_at TEXT
feedback note TEXT'
migrate() {
  echo "$COLUMNS" | while read -r table column type; do
    have=$(rows "SELECT COUNT(*) AS n FROM pragma_table_info('$table') WHERE name = '$column'" |
           python3 -c 'import json, sys; print(json.load(sys.stdin)[0]["results"][0]["n"])')
    if [ "$have" = 0 ]; then
      echo "$table: adding $column"
      run "ALTER TABLE $table ADD COLUMN $column $type" > /dev/null
    fi
  done
}
# The entries listed: the messages, and the contacts given alone (a name or
# an e-mail without a message, see app/cloudflare/feedback.js) of browsers
# without messages; the app offers to give one after a first message, with
# the same uid: it goes with the messages of the uid
SHOWN="(message <> '' OR ((COALESCE(name, '') <> '' OR COALESCE(email, '') <> '')
        AND NOT EXISTS (SELECT 1 FROM feedback m WHERE m.uid = f.uid AND m.message <> '')))"
# The name and e-mail of an entry: its own, or the last its uid gave
contact() { echo "COALESCE(NULLIF(f.$1, ''), (SELECT c.$1 FROM feedback c WHERE c.uid = f.uid AND COALESCE(c.$1, '') <> '' ORDER BY c.created_at DESC LIMIT 1)) AS $1"; }
# The entries ID... (see ids) and the contacts given alone by their uids
with_contacts() { echo "($1 OR (message = '' AND uid IN (SELECT uid FROM feedback WHERE $1)))"; }
ENTRY="f.id, f.created_at, $(contact name), $(contact email), f.message, f.version, f.bundle, f.country, f.status, f.status_at, f.note"
number() { case ${1:-x} in *[!0-9]*) echo "$0: $QUERY: not a number: $1" >&2; exit 2 ;; esac; }
quote() { printf "'%s'" "$(printf '%s' "$1" | sed "s/'/''/g")"; }

case $QUERY in
  count)
    run "SELECT (SELECT COUNT(*) FROM subscribers) AS subscribers,
                (SELECT COUNT(*) FROM feedback WHERE message <> '') AS messages,
                (SELECT COUNT(DISTINCT uid) FROM feedback) AS writers,
                (SELECT COUNT(*) FROM replies) AS replies,
                (SELECT COUNT(DISTINCT signature) FROM crashes) AS crashes,
                (SELECT COALESCE(SUM(count), 0) FROM crashes) AS crash_reports" ;;
  subscribers)
    run "SELECT email, created_at FROM subscribers ORDER BY created_at" ;;
  feedback)
    which="status IS NULL" mode=entries OPTIND=1
    while getopts as:1 opt; do
      case $opt in
        a) which=1 ;;
        s) which="status = $(quote "$OPTARG")" ;;
        1) mode=lines ;;
        *) usage ;;
      esac
    done
    shift $((OPTIND - 1))
    n=${1:-50}; number "$n"
    rows "SELECT $ENTRY FROM feedback f WHERE $SHOWN AND $which ORDER BY f.created_at DESC LIMIT $n" | show "$mode" ;;
  conversations)
    which="f.uid IN (SELECT f.uid FROM feedback f WHERE $SHOWN AND f.status IS NULL)"
    [ "${1:-}" != -a ] || which=1
    rows "SELECT $ENTRY, f.uid, NULL AS reply, NULL AS feedback_id FROM feedback f WHERE $SHOWN AND $which
          UNION ALL
          SELECT r.id, r.created_at, NULL, NULL, r.message, NULL, NULL, NULL, NULL, NULL, NULL, r.uid, 1, r.feedback_id
            FROM replies r WHERE r.uid IN (SELECT f.uid FROM feedback f WHERE $SHOWN AND $which)
          ORDER BY uid, created_at" | show conversations ;;
  reply)
    keep_open= OPTIND=1
    while getopts o opt; do
      case $opt in o) keep_open=1 ;; *) usage ;; esac
    done
    shift $((OPTIND - 1))
    [ $# -eq 2 ] && [ -n "$2" ] || usage
    number "$1"
    run "INSERT INTO replies (uid, created_at, message, feedback_id)
           SELECT uid, strftime('%Y-%m-%dT%H:%M:%fZ', 'now'), $(quote "$2"), id FROM feedback WHERE id = $1" > /dev/null
    [ -n "$keep_open" ] ||
      run "UPDATE feedback SET status = 'done', status_at = strftime('%Y-%m-%dT%H:%M:%fZ', 'now'), note = 'answered'
           WHERE $(with_contacts "id = $1") AND status IS NULL" > /dev/null
    rows "SELECT $ENTRY, f.uid, NULL AS reply, NULL AS feedback_id FROM feedback f WHERE f.uid = (SELECT uid FROM feedback WHERE id = $1) AND $SHOWN
          UNION ALL
          SELECT r.id, r.created_at, NULL, NULL, r.message, NULL, NULL, NULL, NULL, NULL, NULL, r.uid, 1, r.feedback_id
            FROM replies r WHERE r.uid = (SELECT uid FROM feedback WHERE id = $1)
          ORDER BY uid, created_at" | show conversations ;;
  treat)
    status=done note= OPTIND=1
    while getopts s:n: opt; do
      case $opt in s) status=$OPTARG ;; n) note=$OPTARG ;; *) usage ;; esac
    done
    shift $((OPTIND - 1))
    [ -n "$status" ] || usage
    where=$(ids "$@")
    run "UPDATE feedback SET status = $(quote "$status"), status_at = strftime('%Y-%m-%dT%H:%M:%fZ', 'now'),
           note = $( [ -n "$note" ] && quote "$note" || echo NULL ) WHERE $(with_contacts "$where")" > /dev/null
    rows "SELECT $ENTRY FROM feedback f WHERE $where ORDER BY f.created_at DESC" | show lines ;;
  reopen)
    where=$(ids "$@")
    run "UPDATE feedback SET status = NULL, status_at = NULL, note = NULL WHERE $(with_contacts "$where")" > /dev/null
    rows "SELECT $ENTRY FROM feedback f WHERE $where ORDER BY f.created_at DESC" | show lines ;;
  migrate)
    migrate ;;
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
    run "DELETE FROM feedback WHERE uid = '$1'; DELETE FROM replies WHERE uid = '$1'; DELETE FROM crashes WHERE uid = '$1'" ;;
  init)
    case ${SITE_DIR:-} in '') site=$REPO/deploy/site ;; /*) site=$SITE_DIR ;; *) site=$CONF_DIR/$SITE_DIR ;; esac
    for schema in "$site/schema.sql" "$REPO/app/cloudflare/schema.sql"; do
      [ ! -f "$schema" ] || $WRANGLER d1 execute "$DATABASE_NAME" "$WHERE" --file "$schema"
    done
    migrate ;;
  sql)
    [ $# -ge 1 ] || usage
    run "$1" ;;
  *) usage ;;
esac
