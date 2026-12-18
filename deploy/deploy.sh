#!/bin/sh
# Deploy texpresso on Cloudflare: the site (SITE_DIR) and the app as a Worker
# serving static assets on one host (or each on its own host, by a Worker
# of its own: SITE_URL), the bundles and their formats in an R2 bucket with
# its own domain.
#
# Usage: deploy.sh [-y] [-n] CONF COMMAND...
#   release everything after setup, checked first: prints the
#           configuration and what will be done, checks the tools, the
#           logins and the bundles, builds the engine, then runs bundle,
#           format, app and check; it asks before starting (-y: do not
#           ask, -n: stop after printing)
#   setup   create the bucket and let the app read it (CORS)     once
#   bundle  compress and upload the bundles, with their lists    per new bundle
#   format  make the formats when the engine or a bundle changed, upload
#           them                                                 per change of the engine
#           (and those of LuaTeX, with the caches of luaotfload, for the
#           bundles that have LuaLaTeX: see LuaTeX below)
#   app     build the app and deploy it                           per change of the app
#           (format and app build the engine first: nothing to do, and
#           instant, when it is up to date)
#   site    build the site alone and deploy it, when it has a Worker of
#           its own (SITE_URL): the app stays as it is      per change of the site
#   check   fetch what a browser would and check the headers
#
# CONF is a shell file setting (see deploy.conf.example), in which $CONF_DIR
# is its directory:
#   APP_URL         address of the app, in a folder of the site's host,
#                   e.g. https://example.com/beta/; or a host of its own,
#                   e.g. https://edit.example.com/ (with SITE_URL)
#   SITE_URL        the site's address, when the app has a host of its own,
#                   e.g. https://example.com/: the site is then served by a
#                   Worker of its own, SITE_WORKER_NAME (default:
#                   WORKER_NAME-site). none: no site (a test deployment),
#                   the app alone on its host, at APP_URL (its root, e.g.
#                   https://test.example.com/, or a folder)
#   MOVED_FROM      the app's former folder on the site's host, after a move
#                   to a host of its own, e.g. /beta/: a page left there
#                   (deploy/moved.html) brings the projects of each browser to the
#                   app at APP_URL, and sends the links of shared projects
#                   there. With SITE_URL none, the app's former folder on
#                   its host: its addresses are redirected to the app's (the
#                   projects stay, the host being the same)
#   SITE_DIR        the site's files, relative to CONF's directory (default:
#                   deploy/site, a page leading to the app): public/, served
#                   at the root of the site's host, with its _headers and
#                   _redirects; functions/, Pages Functions (functions/A/B.js
#                   answering /A/B); schema.sql, the tables they use
#   SITE_APP_LINK   the app's address as written in the site's pages and
#                   _headers, replaced by APP_URL (default:
#                   https://app.example.com, as in deploy/site)
#   CHANNEL         a label shown next to the app's name, e.g. beta (default:
#                   none), with CHANNEL_TITLE, what it says on hover
#   DEBUG           set: details for debugging shown in the app (the tags of
#                   the call stacks), for a test deployment
#   NEWS            the news shown in the app's feedback panel, a JSON file
#                   relative to CONF's directory (default: app/news.json,
#                   none); [{ "date": "YYYY-MM-DD", "text": "..." }, ...]
#   DATA_URL        public address of the bucket, e.g. https://data.example.com
#   BUCKET          name of the R2 bucket
#   BUNDLES         the bundles the app offers (bundles/bundles.toml), oldest
#                   first (default: tt2022 tt2026), each at the revision that
#                   bundles.toml says. A bundle stores in the bucket only
#                   the files the bundles before it, and its earlier
#                   revisions, do not have: keep them in this order, and add
#                   new ones at the end
#   DEFAULT_BUNDLE  the bundle of new projects (default: the last of BUNDLES)
#   BUNDLES_DIR     where the bundles are, as NAME/ and NAME.deps (default:
#                   bundles/, see bundles/build.py)
#   DATABASE_NAME   the D1 database of the site and the app, made beforehand
#   DATABASE_ID     (wrangler d1 create NAME): the site's functions and the
#                   feedback form find it as DB (tables: SITE_DIR/schema.sql,
#                   app/cloudflare/schema.sql). Without, no feedback form
#   MAILBOX_URL     the mailbox of shared projects (MAILBOX.md) on a server of
#                   its own, e.g. https://vps.example.com/mailbox/ (default:
#                   the Worker's, APP_URL/mailbox/, a Durable Object per
#                   room). Set, new rooms are made there, and the Worker's
#                   drains: it makes none, and its rooms are still used
#                   until they expire, 7 days later
#   MAILBOX_DRAINED set, once these 7 days are over: the app no longer
#                   looks for rooms in the Worker's mailbox
#   WORKER_NAME     name of the Worker (default texpresso)
#   ZONE            Cloudflare zone of the app (default: the last two labels
#                   of its host name)
#   ZONE_ID         id of the zone of DATA_URL: setup then connects the
#                   bucket to that domain (otherwise, do it in the dashboard)
#   RCLONE_REMOTE   rclone remote of R2 (default r2)
#   ENGINE_BUILD    the engine build to deploy (default: build/driver/retcon,
#                   driver/Makefile)
#   OUT             working directory (default: build/deploy)
#   NO_MINIFY       set: app deploys the JavaScript as it is, not minified
#                   (deploy/minify.mjs: the source maps of each version are
#                   kept in OUT/maps/VERSION, to read the stacks of the crash
#                   reports: node deploy/minify.mjs -stack OUT/maps/VERSION)
#   ESBUILD         how to run esbuild, for the minification (default:
#                   npx --yes esbuild@0.28.2)
#   WRANGLER        how to run wrangler (default: npx --yes wrangler@4)
#   COMPRESS        br (default): the files of the bucket are stored
#                   compressed with brotli when that makes them smaller,
#                   to be served with Content-Encoding: br, as they are;
#                   none: stored and served as they are (more bytes, for a
#                   host that cannot serve them so). The app reads either
#                   (deploy/BUNDLES.md). Changed for a bucket that has
#                   bundles: RECHECK=1 uploads their files again
#   RECHECK         set: bundle compares again every file of the bundles
#                   with their compressed copy and with the bucket, instead
#                   of trusting the lists there (minutes per bundle)
#
# Bucket layout, all immutable, for the revision REV of the bundle NAME
# (ID: NAME/vREV, e.g. tt2026/v1):
#   files/ID/FILE~h   the files of ID that no bundle before it has (same
#                     name, same contents), each with its sha256 on a first
#                     line (~h)
#   ID.lst            the names of the files of ID, under @FOLDER lines: the
#                     folder of files/ holding them, then its packs, if
#                     any ('@packs/ID' and a line per pack, see
#                     bundles/make-packs.py). Uploaded once its files and
#                     packs are, and never changed
#   files/packs/ID/N~h  the packs of ID: the files most documents read, and
#                     the small ones, a download for several
#   ID.sums           the sha256 of the files of ID: for the bundles after
#                     it (see bundle-lists.py)
#   ID-HASH.deps      what to download together, named by contents
#   ID-HASH.fmt       the formats, named by their contents
#   ID-HASH.luatex.fmt          the LuaTeX formats, and the caches of
#   ID-HASH.luatex-cache        luaotfload made with them (ustar; no .tar)
#
# LuaTeX: LuaLaTeX is offered with the bundles that have it (lualatex.ini,
# luaotfload.sty and luaotfload-main.lua: a bundle built with the Lua files),
# when the engine build has the LuaTeX engine (dluatex-bin.*, dluatex-node.*:
# LUATEX_native and LUATEX_wasm, driver/doc/RETCON.md). Its format and the
# caches of luaotfload are made by deploy/luatex-format.sh (with node), from
# the bundle and app/manual.tex.

set -eu
usage() { sed -n '2,/^$/s/^# \{0,1\}//p' "$0" >&2; exit 2; }
YES= DRY=
while getopts yn opt; do
  case $opt in y) YES=1 ;; n) DRY=1 ;; *) usage ;; esac
done
shift $((OPTIND - 1))
[ $# -ge 2 ] || usage

DEPLOY=$(cd "$(dirname "$0")" && pwd)
REPO=$(dirname "$DEPLOY")
APP=$REPO/app
DRIVER=$REPO/driver

CONF=$1; shift
[ -f "$CONF" ] || { echo "$0: $CONF: no such file" >&2; exit 1; }
# The configuration can refer to files next to it as $CONF_DIR/...
CONF_DIR=$(cd "$(dirname "$CONF")" && pwd)
. "$CONF_DIR/$(basename "$CONF")"

: "${APP_URL:?APP_URL is not set}" "${DATA_URL:?DATA_URL is not set}" "${BUCKET:?BUCKET is not set}"
# Settings of the layout before bundles had names
for old in BUNDLE_VERSION BUNDLE_DIR BUNDLE_HASHED FORMAT DEPS; do
  if eval "[ -n \"\${$old+set}\" ]"; then
    echo "$0: $CONF sets $old, which BUNDLES replaces: remove it (see deploy.conf.example)" >&2
    exit 1
  fi
done
# The site's redirects are in SITE_DIR/public/_redirects
for old in OLD_PATHS; do
  if eval "[ -n \"\${$old+set}\" ]"; then
    echo "$0: $CONF sets $old: the site's redirects are in SITE_DIR/public/_redirects now, remove it" >&2
    exit 1
  fi
done
BUNDLES=${BUNDLES:-"tt2022 tt2026"}
DEFAULT_BUNDLE=${DEFAULT_BUNDLE:-${BUNDLES##* }}
BUNDLES_DIR=${BUNDLES_DIR:-$REPO/bundles}
WORKER_NAME=${WORKER_NAME:-texpresso}
COMPRESS=${COMPRESS:-br}
case $COMPRESS in br|none) ;; *) echo "$0: COMPRESS=$COMPRESS: br or none" >&2; exit 1 ;; esac
export COMPRESS
# (relative to the configuration's directory)
in_conf_dir() { case $1 in /*) echo "$1" ;; *) echo "$CONF_DIR/$1" ;; esac; }
if [ -n "${SITE_DIR:-}" ]; then SITE=$(in_conf_dir "$SITE_DIR"); else SITE=$REPO/deploy/site; fi
# The app's address in the site's pages and headers, made APP_URL's
SITE_APP_LINK=${SITE_APP_LINK:-https://app.example.com}
SITE_APP_LINK=${SITE_APP_LINK%/}
if [ -n "${NEWS:-}" ]; then NEWS=$(in_conf_dir "$NEWS"); else NEWS=$APP/news.json; fi
SITE_URL=${SITE_URL:-}
MOVED_FROM=${MOVED_FROM:-}
DATABASE_NAME=${DATABASE_NAME:-}
DATABASE_ID=${DATABASE_ID:-}
MAILBOX_URL=${MAILBOX_URL:-}
MAILBOX_DRAINED=${MAILBOX_DRAINED:-}
CHANNEL=${CHANNEL:-}
CHANNEL_TITLE=${CHANNEL_TITLE:-}
DEBUG=${DEBUG:-}
# TEXT in a JavaScript string between single quotes, of awk's -v (which
# reads \ escapes: doubled)
js_text() { printf '%s' "$1" | sed -e 's/\\/\\\\\\\\/g' -e "s/'/\\\\\\\\'/g"; }
DROPBOX_APP_KEY=${DROPBOX_APP_KEY:-}
RCLONE_REMOTE=${RCLONE_REMOTE:-r2}
ENGINE_BUILD=${ENGINE_BUILD:-$REPO/build/driver/retcon}
OUT=${OUT:-$REPO/build/deploy}
WRANGLER=${WRANGLER:-npx --yes wrangler@4}
ZONE_ID=${ZONE_ID:-}

# https://example.com/tex/ → origin https://example.com, host example.com, path tex
APP_URL=${APP_URL%/}/
DATA_URL=${DATA_URL%/}
ORIGIN=$(printf '%s\n' "$APP_URL" | sed -E 's|^(https?://[^/]+).*|\1|')
APP_HOST=${ORIGIN#*://}
APP_PATH=${APP_URL#"$ORIGIN"/}; APP_PATH=${APP_PATH%/}
die() { echo "$0: $*" >&2; exit 1; }
# A path of the site's host left free: no file of the site's public/ there, and no
# redirect taking it (redirects run before the assets)
free_path() { # PATH WHAT
  [ ! -e "$SITE/public/$1" ] || die "$SITE/public/$1 is in the way of $2"
  [ -f "$SITE/public/_redirects" ] || return 0
  while read -r from to _; do
    case $from in "/$1"|"/$1/"|"/$1/"*|"/$1*")
      die "$SITE/public/_redirects sends $from to $to: $2 would not be reached" ;;
    esac
  done < "$SITE/public/_redirects"
}
# The site on the app's host (SPLIT empty), or on its own (SPLIT=1): then
# built in SITE_OUT, for a Worker of its own; or none (NO_SITE=1)
SPLIT= MOVED_PATH= NO_SITE=
if [ "$SITE_URL" = none ]; then
  NO_SITE=1 SITE_URL= SITE_ORIGIN=$ORIGIN SITE_HOST=$APP_HOST
  if [ -n "$MOVED_FROM" ]; then
    MOVED_PATH=${MOVED_FROM#/}; MOVED_PATH=${MOVED_PATH%/}
    case $MOVED_PATH in ''|*[!A-Za-z0-9._/-]*) die "MOVED_FROM $MOVED_FROM: a folder of the app's host, e.g. /beta/" ;; esac
    [ "$MOVED_PATH" != "$APP_PATH" ] || die "MOVED_FROM $MOVED_FROM: the app is there (APP_URL $APP_URL)"
  fi
elif [ -n "$APP_PATH" ]; then
  [ -z "$SITE_URL" ] || [ "${SITE_URL%/}" = "$ORIGIN" ] ||
    die "SITE_URL $SITE_URL: with the app in a folder of a host (APP_URL $APP_URL), the site is on that host"
  [ -z "$MOVED_FROM" ] || die "MOVED_FROM is for an app on a host of its own (APP_URL $APP_URL)"
  SITE_ORIGIN=$ORIGIN SITE_HOST=$APP_HOST
  free_path "$APP_PATH" "the app (APP_URL $APP_URL)"
else
  [ -n "$SITE_URL" ] || die "APP_URL $APP_URL: the app on a host of its own needs SITE_URL, the site's address (or put the app in a folder of the site's host, e.g. /beta/)"
  SPLIT=1
  SITE_URL=${SITE_URL%/}/
  SITE_ORIGIN=$(printf '%s\n' "$SITE_URL" | sed -E 's|^(https?://[^/]+).*|\1|')
  [ "$SITE_URL" = "$SITE_ORIGIN/" ] || die "SITE_URL $SITE_URL: the site is at the root of its host"
  [ "$SITE_ORIGIN" != "$ORIGIN" ] || die "SITE_URL $SITE_URL: the site and the app on the same host: put the app in a folder of it"
  SITE_HOST=${SITE_ORIGIN#*://}
  SITE_WORKER_NAME=${SITE_WORKER_NAME:-$WORKER_NAME-site}
  if [ -n "$MOVED_FROM" ]; then
    MOVED_PATH=${MOVED_FROM#/}; MOVED_PATH=${MOVED_PATH%/}
    case $MOVED_PATH in ''|*[!A-Za-z0-9._/-]*) die "MOVED_FROM $MOVED_FROM: a folder of the site, e.g. /beta/" ;; esac
    free_path "$MOVED_PATH" "the page of the former address (MOVED_FROM $MOVED_FROM)"
  fi
fi
if [ -n "$SPLIT" ]; then SITE_OUT=$OUT/site; else SITE_OUT=$OUT/app; fi
[ -n "$NO_SITE" ] || [ -d "$SITE/public" ] || die "SITE_DIR: $SITE has no public/"
[ -f "$NEWS" ] || die "NEWS: no $NEWS"
if [ -n "$DATABASE_NAME$DATABASE_ID" ] && { [ -z "$DATABASE_NAME" ] || [ -z "$DATABASE_ID" ]; }; then
  die "set both DATABASE_NAME and DATABASE_ID, or neither"
fi

# The version of the app, shown with the feedback it sends
VERSION=$(git -C "$REPO" describe --always --dirty 2>/dev/null || echo "no git")
ZONE=${ZONE:-$(printf '%s\n' "${APP_HOST%:*}" | awk -F. '{ print (NF > 1 ? $(NF-1) "." : "") $NF }')}

REMOTE=$RCLONE_REMOTE:$BUCKET
IMMUTABLE='Cache-Control: public, max-age=31536000, immutable'
# Uploads use --s3-no-check-bucket: setup creates the bucket, and a token
# for objects only may not create buckets, which rclone otherwise tries

# What this bucket holds: its lists and sums, which do not change
CACHE=$OUT/bucket-$(printf '%s' "$BUCKET" | tr -c 'A-Za-z0-9._-' _)
mkdir -p "$CACHE" "$OUT/formats"
say() { printf '\n== %s\n' "$*"; }

# The engines built for ENGINE_BUILD (driver/Makefile), and the native engine
# making the formats, the deployed engine's own
FORMAT_ENGINE=$ENGINE_BUILD/dxetex-bin.exe

# The files of the bundle $1:
#   B     its name          R     its revision (bundles.toml)
#   ID    B/vR, its name in the bucket
#   BDIR  the bundle        BDEPS its prefetch lists
#   BDIRS, BUSAGE   the directories of its files, how many documents read
#                   each (make-prefetch.py): what its packs are made of
#   BPACKS          its packs
#   BFMT  its format        BR    its compressed copy (the files it stores)
#   BLIST its list as in the bucket (in CACHE, see bundle)
#   LDIR  where its LuaTeX format LFMT and caches LTAR are made
use() {
  B=$1 BDIR=$BUNDLES_DIR/$1 BDEPS=$BUNDLES_DIR/$1.deps
  BDIRS=$BUNDLES_DIR/$1.dirs BUSAGE=$BUNDLES_DIR/$1.usage
  R=$(toml revision); R=${R:-1}
  case $R in ''|*[!0-9]*|0*) echo "$0: bundles.toml: revision '$R' of $B: a number from 1" >&2; exit 1 ;; esac
  ID=$B/v$R
  BFMT=$OUT/formats/$B-v$R.fmt BR=$OUT/$B-v$R-$COMPRESS BLIST=$CACHE/$ID.lst BPACKS=$OUT/$B-v$R.packs
  LDIR=$OUT/formats/$B-v$R-luatex
  LFMT=$LDIR/texpresso.fmt LTAR=$LDIR/luatex-cache.tar
  mkdir -p "$CACHE/$B"
}
bundle_sum() { cat "$BDIR/SHA256SUM"; }
# What bundles.toml says of $B: title, bundle_sha256...
toml() {
  python3 -c 'import sys, tomllib
b = tomllib.load(open(sys.argv[1], "rb")).get(sys.argv[2], {})
print(b.get(sys.argv[3], ""))' "$REPO/bundles/bundles.toml" "$B" "$1"
}

# An object of the bucket, stored compressed or not, into a file; fails
# when it is not there
fetch() {
  rclone cat --s3-no-check-bucket "$REMOTE/$1" > "$2.tmp" 2>/dev/null && [ -s "$2.tmp" ] || { rm -f "$2.tmp"; return 1; }
  brotli -dc < "$2.tmp" > "$2" 2>/dev/null || mv -f "$2.tmp" "$2"
  rm -f "$2.tmp"
}
# A file into the bucket, compressed unless COMPRESS=none
put() {
  if [ "$COMPRESS" = none ]; then
    rclone copyto "$1" "$REMOTE/$2" --s3-no-check-bucket \
      --header-upload "Content-Type: $3" --header-upload "$IMMUTABLE"
    return
  fi
  brotli -q 11 -f -o "$OUT/put.br" "$1"
  rclone copyto "$OUT/put.br" "$REMOTE/$2" --s3-no-check-bucket \
    --header-upload 'Content-Encoding: br' --header-upload "Content-Type: $3" \
    --header-upload "$IMMUTABLE"
}

# The files of the bundles' folders (NAME/vREV.lst...), listed once: whether
# a list is there must not be guessed from a failure. A folder without
# files yet is "not found".
TOP= LISTED=
list_top() {
  LISTED=1 TOP=
  for name in $BUNDLES; do
    if ! files=$(rclone lsf --s3-no-check-bucket --files-only "$REMOTE/$name" 2> "$OUT/lsf.err"); then
      grep -q 'directory not found' "$OUT/lsf.err" || { cat "$OUT/lsf.err" >&2; echo "$0: cannot list $REMOTE/$name" >&2; exit 1; }
      files=
    fi
    TOP="$TOP$(printf '%s\n' "$files" | sed "/./s|^|$name/|")
"
  done
}
in_bucket() { printf '%s\n' "$TOP" | grep -qxF "$1"; }

# The revisions of bundles in the bucket before $ID, as LIST SUMS pairs of
# files in CACHE: those of the bundles before it in BUNDLES, and its own
# earlier ones
earlier() {
  for name in $BUNDLES; do
    for rev in $(printf '%s\n' "$TOP" | sed -n "s|^$name/v\([0-9]*\)\.lst\$|\1|p" | sort -n); do
      [ "$name" != "$B" ] || [ "$rev" -lt "$R" ] || continue
      id=$name/v$rev
      for f in "$id.lst" "$id.sums"; do
        [ -f "$CACHE/$f" ] || fetch "$f" "$CACHE/$f" || { echo "$0: cannot read $REMOTE/$f" >&2; return 1; }
      done
      echo "$CACHE/$id.lst $CACHE/$id.sums"
    done
    [ "$name" != "$B" ] || break
  done
}

# The state of $ID in the bucket: none, same (its list is there, from this
# bundle), or other (from another bundle of this revision). Fetches the list.
bucket_state() {
  if ! in_bucket "$ID.lst"; then echo none
  elif [ -f "$BLIST" ] || fetch "$ID.lst" "$BLIST"; then
    [ "$(sed -n 1p "$BLIST")" = "# $ID $(bundle_sum) ~h" ] && echo same || echo other
  else
    echo "$0: cannot read $REMOTE/$ID.lst" >&2; exit 1
  fi
}
# Revisions of $B in the bucket after R (bundles.toml from before them?)
later_revisions() {
  printf '%s\n' "$TOP" | sed -n "s|^$B/v\([0-9]*\)\.lst\$|\1|p" | awk -v r="$R" '$1 > r { printf "%sv%s", sep, $1; sep = " " }'
}

# The name of the prefetch lists in the bucket, from their contents (none
# without the file)
deps_name() {
  [ -f "$BDEPS" ] && echo "$ID-$(sha256sum "$BDEPS" | cut -c1-16).deps" || true
}

# The name of the format in the bucket, from its contents
format_name() {
  [ -f "$BFMT" ] || { echo "$0: $BFMT missing: run format" >&2; exit 1; }
  echo "$ID-$(sha256sum "$BFMT" | cut -c1-16).fmt"
}

# LuaTeX: the bundle has LuaLaTeX, the engine build has the LuaTeX engine
has_luatex() {
  [ -f "$BDIR/lualatex.ini" ] && [ -f "$BDIR/luaotfload.sty" ] && [ -f "$BDIR/luaotfload-main.lua" ]
}
LUATEX_FILES="dluatex-bin-jspi.js dluatex-bin-jspi.wasm"
luatex_engine() {
  for f in $LUATEX_FILES dluatex-bin.exe dluatex-node.js dluatex-node.wasm; do
    [ -f "$ENGINE_BUILD/$f" ] || return 1
  done
}
use_luatex() { has_luatex && luatex_engine; }
# Their names in the bucket, from their contents
luatex_names() {
  [ -f "$LFMT" ] && [ -f "$LTAR" ] || { echo "$0: $LDIR: no LuaTeX format: run format" >&2; exit 1; }
  LFMT_NAME=$ID-$(sha256sum "$LFMT" | cut -c1-16).luatex.fmt
  # (no .tar, nor application/x-tar: download managers, as IDM, take the
  # requests of such files from the browser, and the app's fails)
  LTAR_NAME=$ID-$(sha256sum "$LTAR" | cut -c1-16).luatex-cache
}
# What they are made from: the engines, the script, the sample, the bundle
luatex_key() {
  printf '%s %s\n' "$( (cd "$ENGINE_BUILD" && cat dluatex-bin.exe dluatex-node.js dluatex-node.wasm;
    cat "$DEPLOY/luatex-format.sh" "$DEPLOY/luatex-ja.tex" "$DEPLOY/luatex-zh.tex" "$APP/manual.tex") | sha256sum | cut -c1-64)" "$(bundle_sum)"
}
luatex_fresh() {
  [ -f "$LFMT" ] && [ -f "$LTAR" ] && [ -f "$LDIR.stamp" ] && [ "$(cat "$LDIR.stamp")" = "$(luatex_key)" ]
}

# What a format is made from: the engine generating it, and the bundle
format_key() {
  printf '%s %s\n' "$(sha256sum < "$FORMAT_ENGINE" | cut -c1-64)" "$(bundle_sum)"
}
format_fresh() {
  [ -f "$BFMT" ] && [ -f "$FORMAT_ENGINE" ] && [ -f "$BFMT.stamp" ] &&
    [ "$(cat "$BFMT.stamp")" = "$(format_key)" ]
}

setup() {
  say "bucket $BUCKET"
  $WRANGLER r2 bucket info "$BUCKET" > /dev/null 2>&1 || $WRANGLER r2 bucket create "$BUCKET"

  # Any origin may read it: its files are public and immutable, and
  # besides the app (its deployments, a local copy) the VS Code extension
  # reads them from its webview, whose origin is vscode-webview://ID (an
  # ID per installation) or https://HASH.vscode-cdn.net (vscode.dev),
  # which no list of origins can name. One answer for all ('*', not the
  # origin echoed) is also one copy in the data host's cache.
  say "CORS: any origin may read the bucket"
  cat > "$OUT/cors.json" <<EOF
{ "rules": [ { "allowed": { "origins": ["*"], "methods": ["GET", "HEAD"] },
               "maxAgeSeconds": 86400 } ] }
EOF
  $WRANGLER r2 bucket cors set "$BUCKET" --file "$OUT/cors.json" --force

  data_host=${DATA_URL#*://}; data_host=${data_host%%/*}
  if [ -n "$ZONE_ID" ]; then
    say "domain $data_host"
    $WRANGLER r2 bucket domain list "$BUCKET" 2>/dev/null | grep -qF "$data_host" ||
      $WRANGLER r2 bucket domain add "$BUCKET" --domain "$data_host" --zone-id "$ZONE_ID" --force
  else
    echo "ZONE_ID not set: connect $data_host to the bucket in the dashboard (R2 > $BUCKET > Settings > Custom Domains)"
  fi

  say "rclone remote $RCLONE_REMOTE"
  if ! rclone lsf "$REMOTE" --max-depth 1 > /dev/null; then
    echo "$0: rclone cannot read $REMOTE: check the remote $RCLONE_REMOTE in ${RCLONE_CONFIG:-the rclone configuration}" >&2
    exit 1
  fi
  echo "ok"
  cat <<EOF

Left to do in the dashboard, once (see deploy/README.md):
  a cache rule making $data_host eligible for cache
EOF
}

# The bundles in order: each one's list says where its files are, among
# the folders of the bundles before it and its own
bundle() {
  list_top
  for name in $BUNDLES; do
    bundle_one "$name"
  done
}

bundle_one() {
  use "$1"
  [ -f "$BDIR/SHA256SUM" ] || { echo "$0: $BDIR: no bundle there (bundles/build.py $B)" >&2; exit 1; }
  # The bundles after it read its sums
  sums=$OUT/$B.sums
  python3 "$DEPLOY/bundle-lists.py" sums "$BDIR" "$sums"
  state=$(bucket_state)
  case $state in
    other)
      echo "$0: $REMOTE/$ID.lst is that of another bundle ($(sed -n 1p "$BLIST")):" >&2
      echo "  a deployed revision does not change; give this one the next revision in bundles.toml" >&2
      exit 1 ;;
    same)
      if ! in_bucket "$ID.sums"; then
        echo "$0: $REMOTE/$ID.sums missing" >&2; exit 1
      fi
      cp "$sums" "$CACHE/$ID.sums"
      if [ -z "${RECHECK:-}" ]; then
        say "bundle $ID: in the bucket already (RECHECK=1 to check every file)"
        DONE="${DONE}bundle  $ID already in $REMOTE
"
        deps
        return 0
      fi ;;
    none)
      say "bundle $ID: where its files are"
      pairs=$(earlier) || exit 1
      # shellcheck disable=SC2086 # the earlier lists and sums, in pairs
      python3 "$DEPLOY/bundle-lists.py" list "$ID" "$sums" $pairs > "$OUT/$B-v$R.lst" ;;
  esac
  list=$BLIST; [ "$state" = same ] || list=$OUT/$B-v$R.lst

  # The files it stores: those under its own folder
  awk -v own="@$ID" '/^@/ { mine = $0 == own; next } !/^#/ && mine' "$list" > "$OUT/$B.own"
  # Compressing every file takes minutes: skipped when the copy was
  # completed for these files, unless RECHECK is set
  key=$( (bundle_sum; cat "$OUT/$B.own") | sha256sum | cut -c1-64)
  if [ -z "${RECHECK:-}" ] && [ "$(cat "$BR.done" 2>/dev/null)" = "$key" ] &&
     [ -f "$BR.br.lst" ] && [ -f "$BR.raw.lst" ]; then
    say "bundle $ID: compressed already ($(wc -l < "$OUT/$B.own") files)"
  else
    say "bundle $ID: compressing $(wc -l < "$OUT/$B.own") files of $BDIR"
    rm -f "$BR.done"
    FILES=$OUT/$B.own HASHED=1 "$DEPLOY/compress-bundle.sh" "$BDIR" "$BR"
    echo "$key" > "$BR.done"
  fi

  say "bundle $ID: uploading to $REMOTE/files/$ID"
  status=0
  BUNDLE="$BR" "$DEPLOY/upload-bundle.sh" "$REMOTE/files/$ID" "$DATA_URL/files/$ID" "$ORIGIN" || status=$?
  case $status in
    0) DONE="${DONE}bundle  $ID uploaded to $REMOTE/files/$ID
" ;;
    # The files are there: the checks of check say more
    3) DONE="${DONE}bundle  $ID uploaded to $REMOTE/files/$ID, but $DATA_URL/files/$ID does not serve them as expected (see above)
"
       echo "$0: uploaded, but $DATA_URL/files/$ID does not serve the files as expected (see above)" >&2 ;;
    *) exit "$status" ;;
  esac

  # Its packs, before the list that names them
  [ "$state" != none ] || packs

  # The list last, once its files are all there
  if [ "$state" = none ]; then
    say "bundle $ID: lists $ID.sums, $ID.lst"
    put "$sums" "$ID.sums" 'text/plain; charset=utf-8'
    put "$OUT/$B-v$R.lst" "$ID.lst" 'text/plain; charset=utf-8'
    cp "$sums" "$CACHE/$ID.sums"
    mv -f "$OUT/$B-v$R.lst" "$BLIST"
    TOP="$TOP
$ID.lst
$ID.sums"
  fi
  deps
}

# The packs of $B (make-packs.py), if what they are made of is there: their
# section added to its list, then compressed and uploaded to
# files/packs/ID (those there already skipped). A pack made again with the
# same contents is kept, and its compressed copy (compress-bundle.sh
# resumes).
packs() {
  for f in "$BDIRS" "$BDEPS" "$BUSAGE"; do
    [ -f "$f" ] || { say "bundle $ID: no packs ($f missing: bundles/make-prefetch.py)"; return 0; }
  done
  say "bundle $ID: packs"
  python3 "$REPO/bundles/make-packs.py" packs "$BDIR" "$OUT/$B-v$R.lst" "$BPACKS" "packs/$ID" > "$OUT/$B.packs.section"
  (cd "$BPACKS" && ls) > "$OUT/$B.packs.own"
  say "bundle $ID: compressing $(wc -l < "$OUT/$B.packs.own") packs"
  FILES=$OUT/$B.packs.own "$DEPLOY/compress-bundle.sh" "$BPACKS" "$BPACKS-$COMPRESS"
  say "bundle $ID: uploading its packs to $REMOTE/files/packs/$ID"
  status=0
  BUNDLE="$BPACKS-$COMPRESS" "$DEPLOY/upload-bundle.sh" "$REMOTE/files/packs/$ID" "$DATA_URL/files/packs/$ID" "$ORIGIN" || status=$?
  case $status in
    0|3) ;;
    *) exit "$status" ;;
  esac
  cat "$OUT/$B.packs.section" >> "$OUT/$B-v$R.lst"
  DONE="${DONE}bundle  $ID: $(wc -l < "$OUT/$B.packs.own") packs in $REMOTE/files/packs/$ID
"
}

deps() {
  name=$(deps_name)
  if [ -z "$name" ]; then
    say "bundle $ID: no prefetch lists ($BDEPS): the app downloads files one at a time"
  elif in_bucket "$name"; then
    say "bundle $ID: prefetch lists $name already uploaded"
  else
    say "bundle $ID: prefetch lists $name"
    put "$BDEPS" "$name" 'text/plain; charset=utf-8'
    TOP="$TOP
$name"
  fi
}

# The engines deployed (ENGINE_BUILD) and the native one making the formats,
# built from the sources as they are (the libraries of the engines included,
# by the submodule engines, with commode), once per run: make does nothing
# when they are up to date
build_engine() {
  [ -z "$BUILT" ] || return 0
  say "building the engines, if the sources changed"
  make -C "$DRIVER" -j"$(nproc)" profile-retcon NO_NATIVE= NO_WASM=
  BUILT=1
}

format() {
  build_engine
  for name in $BUNDLES; do
    use "$name"
    if ! format_fresh; then
      [ -f "$BDIR/SHA256SUM" ] || { echo "$0: $BDIR: no bundle there (bundles/build.py $B)" >&2; exit 1; }
      say "format $B: making it from $BDIR"
      rm -f "$BFMT"
      make -C "$DRIVER" "$BFMT" FORMAT="$BFMT" BUNDLE="$(realpath "$BDIR")" FORMAT_ENGINE="$FORMAT_ENGINE"
      format_key > "$BFMT.stamp"
    fi
    fmt=$(format_name)
    if [ -n "$(rclone lsf --s3-no-check-bucket "$REMOTE/$fmt" 2>/dev/null)" ]; then
      say "format $B: $fmt already uploaded"
      DONE="${DONE}format  $fmt already uploaded
"
    else
      say "format $B: $fmt"
      put "$BFMT" "$fmt" application/octet-stream
      DONE="${DONE}format  $fmt uploaded
"
    fi
    format_luatex
  done
}

# The LuaTeX format of $B, and the caches of luaotfload
format_luatex() {
  if ! has_luatex; then
    say "format $B: no LuaLaTeX (the bundle has no luaotfload-main.lua: built without the Lua files)"
    return 0
  elif ! luatex_engine; then
    say "format $B: no LuaLaTeX: the engine build has no LuaTeX engine (LUATEX_native, LUATEX_wasm)"
    return 0
  fi
  if ! luatex_fresh; then
    say "format $B: making the LuaTeX format from $BDIR"
    rm -f "$LDIR.stamp"
    "$DEPLOY/luatex-format.sh" "$ENGINE_BUILD" "$BDIR" "$APP/manual.tex" "$LDIR"
    luatex_key > "$LDIR.stamp"
  fi
  luatex_names
  for pair in "$LFMT $LFMT_NAME application/octet-stream" "$LTAR $LTAR_NAME application/octet-stream"; do
    set -- $pair
    if [ -n "$(rclone lsf --s3-no-check-bucket "$REMOTE/$2" 2>/dev/null)" ]; then
      say "format $B: $2 already uploaded"
      DONE="${DONE}format  $2 already uploaded
"
    else
      say "format $B: $2"
      put "$1" "$2" "$3"
      DONE="${DONE}format  $2 uploaded
"
    fi
  done
}

# The Pages Functions of the site, as site.js for the Worker: functions/A/B.js
# serves /A/B, functions/A/index.js /A
site_functions() {
  echo "// The Pages Functions of the site (deploy.sh)"
  routes= i=0
  for f in $(cd "$SITE/functions" && find . -name '*.js' | sort); do
    f=${f#./}
    case $f in
      *'['*|*_middleware.js) echo "$0: $SITE/functions/$f: only plain paths are served (no [param], no middleware)" >&2; return 1 ;;
    esac
    path=/${f%.js}; path=${path%/index}
    echo "import * as f$i from './functions/$f';"
    routes="$routes    '${path:-/}': f$i,
"
    i=$((i + 1))
  done
  printf 'export const SITE_ROUTES = {\n%s};\n' "$routes"
}

# The D1 database as a binding of wrangler.jsonc (empty without one)
database_binding() {
  [ -z "$DATABASE_ID" ] || printf '\n  "d1_databases": [ { "binding": "DB", "database_name": "%s", "database_id": "%s" } ],' \
    "$DATABASE_NAME" "$DATABASE_ID"
}

# The site in $SITE_OUT/assets: in the app's (app adds its headers then),
# or for a Worker of its own (SPLIT), with its headers, functions and
# wrangler.jsonc
build_site() {
  site=$SITE_OUT/assets
  mkdir -p "$site"
  rsync -a --exclude _headers "$SITE/public/" "$site/"
  [ ! -d "$SITE/functions" ] || rsync -a "$SITE/functions/" "$SITE_OUT/functions/"
  # The page left at the app's former address
  if [ -n "$MOVED_PATH" ]; then
    mkdir -p "$site/$MOVED_PATH"
    sed -e "s|@APP_URL@|$APP_URL|g" "$REPO/deploy/moved.html" > "$site/$MOVED_PATH/index.html"
    # (its manual, at the app's)
    printf '/%s/manual.html %smanual.html 301\n' "$MOVED_PATH" "$APP_URL" >> "$site/_redirects"
  fi
  # The site's links to the app, and the policy letting it show the app in
  # a frame (the page of the former address), are written for
  # SITE_APP_LINK: made those of APP_URL
  find "$site" -name '*.html' -exec sed -i -e "s|$SITE_APP_LINK/|$APP_URL|g" -e "s|$SITE_APP_LINK|${APP_URL%/}|g" {} +
  [ -n "$SPLIT" ] || return 0

  [ ! -f "$SITE/public/_headers" ] || sed -e "s|$SITE_APP_LINK|$ORIGIN|g" "$SITE/public/_headers" > "$site/_headers"
  cp "$APP/cloudflare/site-worker.js" "$APP/cloudflare/pages.js" "$APP/cloudflare/site.js" "$SITE_OUT/"
  if [ -d "$SITE/functions" ]; then
    site_functions > "$SITE_OUT/site.js" || exit 1
  fi
  cat > "$SITE_OUT/wrangler.jsonc" <<EOF
{
  "name": "$SITE_WORKER_NAME",
  "main": "site-worker.js",
  "compatibility_date": "2026-10-01",
  "workers_dev": false,
  "assets": { "directory": "assets", "binding": "ASSETS", "html_handling": "auto-trailing-slash", "not_found_handling": "none" },$(database_binding)
  "routes": [
    { "pattern": "$SITE_HOST", "custom_domain": true }
  ]
}
EOF
  echo "site: $(find "$site" -type f | wc -l) files, $(du -sh "$site" | cut -f1)"
}

# The site alone: its Worker deployed, the app's left as it is
site() {
  [ -z "$NO_SITE" ] || die "no site in $CONF (SITE_URL none)"
  [ -n "$SPLIT" ] || die "the site is served by the app's Worker, with the app: deploy.sh CONF app"
  say "building $SITE_OUT"
  rm -rf "${SITE_OUT:?}"
  build_site
  [ -z "${BUILD_ONLY:-}" ] || return 0
  if [ -n "$DATABASE_ID" ] && [ -f "$SITE/schema.sql" ]; then
    say "database $DATABASE_NAME: the tables of the site"
    (cd "$SITE_OUT" && $WRANGLER d1 execute "$DATABASE_NAME" --remote --yes --file "$SITE/schema.sql")
  fi
  say "deploying $SITE_WORKER_NAME: the site on $SITE_ORIGIN/${MOVED_PATH:+, the page of the former address on /$MOVED_PATH/}"
  (cd "$SITE_OUT" && $WRANGLER deploy)
  DONE="${DONE}site    deployed on $SITE_ORIGIN/
"
}

app() {
  build_engine
  # The code of the app written in OCaml, app/ocaml*.js (not in git)
  say "building app/ocaml.js, app/ocaml-worker.js, app/ocaml-spell.js"
  make -C "$REPO/ocaml"
  say "building $OUT/app${SPLIT:+ and $SITE_OUT}${NO_SITE:+ (no site)}"
  # The site, and the app in its folder (or on its own host)
  site=$SITE_OUT/assets
  dir=$OUT/app/assets${APP_PATH:+/$APP_PATH}
  rm -rf "$OUT/app" "$OUT/site"
  mkdir -p "$dir"
  [ -n "$NO_SITE" ] || build_site
  # The dictionaries of the spell checker are made, not in git
  [ -f "$APP/vendor/dictionaries/index.json" ] ||
    echo "warning: no dictionaries for the spell checker: run app/vendor/dictionaries/build.sh" >&2
  rsync -a --exclude '*.map' --exclude build.sh --exclude .gitignore \
    "$APP/index.html" "$APP/manual.html" "$APP/manual" "$APP/worker.js" "$APP/manual.tex" "$APP/favicon.svg" \
    "$APP/ocaml.js" "$APP/ocaml-worker.js" "$APP/engine-thread.js" "$APP/ocaml-spell.js" "$APP/minted" "$APP/spell-worker.js" "$APP/dropbox.html" "$APP/import.html" \
    "$APP/sw.js" "$APP/manifest.webmanifest" "$APP/icons" \
    "$APP/vendor" "$dir/"
  cp "$NEWS" "$dir/news.json"
  for f in dxetex-bin-jspi.js dxetex-bin-jspi.wasm xdvipdfmx.js xdvipdfmx.wasm; do
    cp -L "$ENGINE_BUILD/$f" "$dir/$f"
  done
  # The LuaTeX engine, if built
  if luatex_engine; then
    for f in $LUATEX_FILES; do cp -L "$ENGINE_BUILD/$f" "$dir/$f"; done
  fi

  # config.js with the bundles of this deployment, at their revision; their
  # formats are those uploaded by format
  {
    echo "    bundles: {"
    for name in $BUNDLES; do
      use "$name"
      # (the engine deployed loads formats made by its own build only)
      format_fresh || die "$BFMT was not made by this engine and bundle: run format"
      deps=$(deps_name) fmt=$(format_name) title=$(toml title | tr -d "'\\\\")
      luatex=
      if use_luatex; then
        luatex_fresh || die "$LDIR: the LuaTeX format was not made by this engine and bundle: run format"
        luatex_names
        luatex="
            luatexFormat: '$DATA_URL/$LFMT_NAME',
            luatexCache: '$DATA_URL/$LTAR_NAME',"
      fi
      cat <<EOF
        '$B': {
            title: '$title',
            files: '$DATA_URL/files/',
            list: '$DATA_URL/$ID.lst',
            deps: '${deps:+$DATA_URL/$deps}',
            format: '$DATA_URL/$fmt',$luatex
        },
EOF
    done
    echo "    },"
  } > "$OUT/bundles.js"
  # (an empty value would make config.js invalid, and the app stop: refused)
  awk -v bundles="$OUT/bundles.js" -v fallback="$DEFAULT_BUNDLE" '
    function set(name, value) {
      if (value == "") { printf "deploy.sh: no value for %s in config.js\n", name > "/dev/stderr"; exit 1 }
      printf "    %s: %s,\n", name, value
    }
    /^    bundles: \{/ { skip = 1; while ((getline line < bundles) > 0) print line; next }
    skip { if (/^    \},/) skip = 0; next }
    /^    defaultBundle: / { printf "    defaultBundle: \x27%s\x27,\n", fallback; next }
    /^    feedback: / { set("feedback", feedback); next }
    /^    crashes: / { set("crashes", crashes); next }
    /^    mailbox: / { set("mailbox", mailbox); next }
    /^    mailboxDraining: / { set("mailboxDraining", draining); next }
    /^    dropbox: / { set("dropbox", dropbox); next }
    /^    movedFrom: / { set("movedFrom", moved); next }
    /^    channel: / { set("channel", channel); next }
    /^    debug: / { set("debug", debug); next }
    /^    version: / { printf "    version: \x27%s\x27,\n", version; next }
    { print }' feedback="$([ -n "$DATABASE_ID" ] && echo "'feedback'" || echo null)" \
      crashes="$([ -n "$DATABASE_ID" ] && echo "'crash'" || echo null)" version="$VERSION" \
      mailbox="'${MAILBOX_URL:-mailbox/}'" \
      dropbox="$([ -n "$DROPBOX_APP_KEY" ] && echo "{ appKey: '$DROPBOX_APP_KEY' }" || echo null)" \
      moved="$([ -n "$MOVED_PATH" ] && [ -z "$NO_SITE" ] && echo "'$SITE_ORIGIN'" || echo null)" \
      channel="$([ -n "$CHANNEL" ] && echo "{ label: '$(js_text "$CHANNEL")', title: '$(js_text "$CHANNEL_TITLE")' }" || echo null)" \
      debug="$([ -n "$DEBUG" ] && echo true || echo false)" \
      draining="$(if [ -n "$MAILBOX_URL" ] && [ -z "$MAILBOX_DRAINED" ]; then echo "[ 'mailbox/' ]"; else echo '[]'; fi)" \
    "$APP/config.js" > "$dir/config.js"

  # The JavaScript minified, its maps kept out of the deployment
  if [ -z "${NO_MINIFY:-}" ]; then
    node "$DEPLOY/minify.mjs" "$dir" "$OUT/maps/$VERSION" || exit 1
  fi

  # The Content-Security-Policy of the app's pages (deploy/csp.py: from the
  # pages as deployed, their inline scripts by hash), after the other rules:
  # report-only, enforced or none (CSP in the configuration)
  page_rules() {
    case "${CSP:-report-only}" in
      off) return ;;
      enforce) name=Content-Security-Policy ;;
      *) name=Content-Security-Policy-Report-Only ;;
    esac
    policy=$(python3 "$DEPLOY/csp.py" "$dir") || exit 1
    base="/${APP_PATH:+$APP_PATH/}"
    for page in "$dir"/*.html; do
      page=$(basename "$page" .html)
      # (Cloudflare serves the pages without .html, index as the folder)
      if [ "$page" = index ]; then paths="$base ${base}index.html"; else paths="$base$page $base$page.html"; fi
      for path in $paths; do
        printf '\n%s\n  %s: %s\n' "$path" "$name" "$policy"
      done
    done
  }

  # The app's headers in the site's rule (see below): none of the site's
  # policies, as the app runs wasm and workers, and reads the bucket, which
  # they (for its own pages) would forbid
  cat > "$OUT/app-headers" <<EOF
  ! Content-Security-Policy
  ! X-Frame-Options
EOF
  if [ -n "$NO_SITE" ]; then
    # The app alone on its host: its headers everywhere; its former folder
    # leads to it
    {
      echo "/*"
      echo "  X-Content-Type-Options: nosniff"
      echo "  Referrer-Policy: strict-origin-when-cross-origin"
      page_rules
    } > "$OUT/app/assets/_headers"
    if [ -n "$MOVED_PATH" ]; then
      printf '/%s %s 301
/%s/* %s:splat 301
' "$MOVED_PATH" "/$APP_PATH${APP_PATH:+/}" \
        "$MOVED_PATH" "/$APP_PATH${APP_PATH:+/}" > "$OUT/app/assets/_redirects"
    fi
  elif [ -n "$SPLIT" ]; then
    # The app on its own host: its headers, and the site's on the site's.
    # import.html is shown in a frame by the page of the former address only
    {
      echo "/*"
      echo "  X-Content-Type-Options: nosniff"
      echo "  Referrer-Policy: strict-origin-when-cross-origin"
      # (Cloudflare answers import.html with a redirect to /import)
      for path in /import.html /import; do
        echo
        echo "$path"
        echo "  Content-Security-Policy: frame-ancestors $SITE_ORIGIN"
      done
      page_rules
    } > "$OUT/app/assets/_headers"
    # The app's former folder on its new host, and the site's addresses
    # sent there (/test...), lead to the app
    if [ -n "$MOVED_PATH" ]; then
      {
        printf '/%s\n/%s/*\n' "$MOVED_PATH" "$MOVED_PATH"
        [ ! -f "$SITE/public/_redirects" ] ||
          awk -v to="/$MOVED_PATH/" '$1 !~ /^#/ && index($2, to) == 1 { print $1 }' "$SITE/public/_redirects"
      } | awk '!seen[$0]++ { print $0 " / 301" }' > "$OUT/app/assets/_redirects"
    fi
  else
    # Of two rules with the same pattern, only one applies: the app's
    # headers go in the site's rule for its folder, if any
    rule="/$APP_PATH/*"
    {
      [ ! -f "$SITE/public/_headers" ] || sed -e "s|$SITE_APP_LINK|$ORIGIN|g" "$SITE/public/_headers"
      grep -qxF "$rule" "$SITE/public/_headers" 2>/dev/null || { echo; echo "$rule"; }
    } | awk -v rule="$rule" -v app="$OUT/app-headers" '
      { print }
      $0 == rule { while ((getline line < app) > 0) print line }' > "$site/_headers"
    page_rules >> "$site/_headers"
  fi

  # Runs for addresses that are not assets (nor redirects): signalling,
  # feedback and the site's functions (with the site, if on its own host)
  cp "$APP/cloudflare/worker.js" "$APP/cloudflare/feedback.js" "$APP/cloudflare/crashes.js" \
    "$APP/cloudflare/mailbox.js" "$APP/cloudflare/pages.js" "$APP/cloudflare/site.js" "$OUT/app/"
  # (the site's functions: with the app's Worker when the site is on its host)
  if [ -d "$SITE/functions" ] && [ -z "$NO_SITE" ] && [ -z "$SPLIT" ]; then
    site_functions > "$OUT/app/site.js" || exit 1
  fi
  vars=
  [ -z "$MAILBOX_URL" ] || vars=', "MAILBOX_DRAIN": "1"'
  database=$(database_binding)
  cat > "$OUT/app/wrangler.jsonc" <<EOF
{
  "name": "$WORKER_NAME",
  "main": "worker.js",
  "compatibility_date": "2026-10-01",
  "workers_dev": false,
  "assets": { "directory": "assets", "binding": "ASSETS", "html_handling": "auto-trailing-slash", "not_found_handling": "none" },
  "vars": { "APP_PATH": "$APP_PATH"$vars },$database
  "durable_objects": { "bindings": [ { "name": "ROOMS", "class_name": "Room" },
                                    { "name": "MAILBOX", "class_name": "MailboxRoom" } ] },
  "migrations": [ { "tag": "v1", "new_sqlite_classes": [ "Room" ] },
                  { "tag": "v2", "new_sqlite_classes": [ "MailboxRoom" ] } ],
  "routes": [
    { "pattern": "$APP_HOST", "custom_domain": true }
  ]
}
EOF
  echo "$(find "$OUT/app/assets" -type f | wc -l) files, $(du -sh "$OUT/app/assets" | cut -f1)"
  lua=$(for name in $BUNDLES; do use "$name"; ! use_luatex || printf '%s ' "$B"; done)
  echo "LuaLaTeX with: ${lua:-no bundle}"
  [ -z "${BUILD_ONLY:-}" ] || return 0

  if [ -n "$DATABASE_ID" ]; then
    say "database $DATABASE_NAME: the tables of the site and the app"
    for schema in "$SITE/schema.sql" "$APP/cloudflare/schema.sql"; do
      # The schemas only create what is missing: no need to confirm
      [ ! -f "$schema" ] || (cd "$OUT/app" && $WRANGLER d1 execute "$DATABASE_NAME" --remote --yes --file "$schema")
    done
    # ... and the columns added since, to tables made before them
    WRANGLER=$WRANGLER OUT=$OUT "$REPO/deploy/db.sh" "$CONF_DIR/$(basename "$CONF")" migrate
  fi

  if [ -n "$NO_SITE" ]; then
    say "deploying $WORKER_NAME: the app on $APP_URL, no site${MOVED_PATH:+, /$MOVED_PATH/ redirected to it}"
    (cd "$OUT/app" && $WRANGLER deploy)
  elif [ -z "$SPLIT" ]; then
    say "deploying $WORKER_NAME: the site on $ORIGIN/, the app on $APP_URL"
    (cd "$OUT/app" && $WRANGLER deploy)
  else
    # The app first: the site's host may be the app's custom domain still
    # (before the app had a host of its own), which the site's Worker takes
    say "deploying $WORKER_NAME: the app on $APP_URL"
    (cd "$OUT/app" && $WRANGLER deploy)
    say "deploying $SITE_WORKER_NAME: the site on $SITE_ORIGIN/${MOVED_PATH:+, the page of the former address on /$MOVED_PATH/}"
    (cd "$SITE_OUT" && $WRANGLER deploy)
  fi
  DONE="${DONE}app     deployed on $APP_URL ($VERSION), bundles $BUNDLES, default $DEFAULT_BUNDLE; $([ -n "$NO_SITE" ] && echo "no site" || echo "site on $SITE_ORIGIN/")
"
}

check() {
  fail=0
  ok() { echo "ok   $*"; }
  ko() { echo "FAIL $*"; fail=1; }
  # header NAME < headers
  header() { tr -d '\r' | sed -n "s/^$1: *//Ip" | head -1; }
  # The headers of the final response (not those of 103 Early Hints)
  get() { curl -s -o /dev/null -D - "$@" | awk '/^HTTP\// { h = "" } { h = h $0 "\n" } END { printf "%s", h }'; }

  say "app $APP_URL"
  h=$(get "$APP_URL")
  [ "$(printf '%s\n' "$h" | head -1 | tr -d '\r' | cut -d' ' -f2)" = 200 ] && ok "index.html" || ko "index.html: $(printf '%s\n' "$h" | head -1)"
  if [ -n "$APP_PATH" ]; then
    loc=$(get "${APP_URL%/}" | header location)
    case $loc in */"$APP_PATH"/) ok "${APP_URL%/} redirects to $loc" ;; *) ko "${APP_URL%/} does not redirect to $APP_URL" ;; esac
  fi
  wasms="dxetex-bin-jspi.wasm xdvipdfmx.wasm"
  ! luatex_engine || wasms="$wasms dluatex-bin-jspi.wasm"
  for f in $wasms; do
    t=$(get "$APP_URL$f" | header content-type)
    [ "$t" = application/wasm ] && ok "$f: $t" || ko "$f: Content-Type '$t', expected application/wasm"
  done
  config=$(curl -s "${APP_URL}config.js")
  printf '%s\n' "$config" | grep -q "^    defaultBundle: '$DEFAULT_BUNDLE'," && ok "config.js: new projects use $DEFAULT_BUNDLE" ||
    ko "config.js: the default bundle is not $DEFAULT_BUNDLE: deploy app again"
  # Signalling for shared projects: a WebSocket handshake (HTTP/1.1, as
  # browsers do)
  code=$(curl -s --http1.1 -o /dev/null -w '%{http_code}' --max-time 5 -H 'Connection: Upgrade' -H 'Upgrade: websocket' \
    -H 'Sec-WebSocket-Version: 13' -H 'Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==' "${APP_URL}signal/deploy-check")
  [ "$code" = 101 ] && ok "signal/: WebSocket accepted" || ko "signal/: HTTP $code, expected 101 (WebSocket)"
  # A policy of the site would stop the app
  [ -z "$(printf '%s\n' "$h" | header content-security-policy)" ] && ok "no Content-Security-Policy on the app" ||
    ko "the app is served with a Content-Security-Policy: check _headers"
  # Feedback: an empty message is refused once the database is reached
  # (nothing saved)
  if [ -n "$DATABASE_ID" ]; then
    r=$(curl -s -X POST -H 'Content-Type: application/json' -H "Origin: $ORIGIN" --data '{}' "${APP_URL}feedback")
    case $r in
      *'Write a message first'*) ok "feedback: the Worker reads the database" ;;
      *) ko "feedback: '$r', expected the refusal of an empty message" ;;
    esac
    printf '%s\n' "$config" | grep -q "^    feedback: 'feedback'," && ok "config.js: feedback form on" ||
      ko "config.js: no feedback form: deploy app again"
    # Crash reports: an empty one is refused (nothing saved)
    r=$(curl -s -X POST -H 'Content-Type: application/json' -H "Origin: $ORIGIN" --data '{}' "${APP_URL}crash")
    case $r in
      *'Not a crash report'*) ok "crash: the Worker takes crash reports" ;;
      *) ko "crash: '$r', expected the refusal of an empty report" ;;
    esac
    printf '%s\n' "$config" | grep -q "^    crashes: 'crash'," && ok "config.js: crash reports on" ||
      ko "config.js: no crash reports: deploy app again"
  fi
  if [ -n "$DROPBOX_APP_KEY" ]; then
    printf '%s\n' "$config" | grep -q "^    dropbox: { appKey: '$DROPBOX_APP_KEY' }," && ok "config.js: Dropbox sync on" ||
      ko "config.js: not the Dropbox app key: deploy app again"
    code=$(curl -s -L -o /dev/null -w '%{http_code}' "${APP_URL}dropbox.html")
    [ "$code" = 200 ] && ok "dropbox.html, the login's way back" || ko "dropbox.html: HTTP $code"
  fi
  # The mailbox: a room nobody made is not there (nothing saved); and the
  # Worker's, draining
  mailboxes=${MAILBOX_URL:-${APP_URL}mailbox/}
  [ -z "$MAILBOX_URL" ] || [ -n "$MAILBOX_DRAINED" ] || mailboxes="$mailboxes ${APP_URL}mailbox/"
  for mailbox in $mailboxes; do
    r=$(curl -s -H "Origin: $ORIGIN" -H 'Authorization: Bearer deploy-check-not-a-token' "${mailbox}deploy-check")
    case $r in
      *'No such room'*) ok "mailbox: $mailbox answers" ;;
      *) ko "mailbox: '$r' from $mailbox, expected 'No such room'" ;;
    esac
  done
  printf '%s\n' "$config" | grep -q "^    mailbox: '${MAILBOX_URL:-mailbox/}'," && ok "config.js: mailbox ${MAILBOX_URL:-${APP_URL}mailbox/}" ||
    ko "config.js: not the mailbox ${MAILBOX_URL:-${APP_URL}mailbox/}: deploy app again"
  if [ -n "$MAILBOX_URL" ] && [ -z "$MAILBOX_DRAINED" ]; then
    printf '%s\n' "$config" | grep -q "^    mailboxDraining: \[ 'mailbox/' \]," &&
      ok "config.js: the Worker's mailbox drains (set MAILBOX_DRAINED 7 days after the move)" ||
      ko "config.js: the Worker's mailbox is not draining: deploy app again"
  fi
  if [ -n "$SPLIT" ]; then
    # The frame the page of the former address brings the projects with
    # (x.html is redirected to x: the headers of the page at the end)
    h=$(get -L "${APP_URL}import.html")
    [ "$(printf '%s\n' "$h" | head -1 | tr -d '\r' | cut -d' ' -f2)" = 200 ] && ok "import.html" || ko "import.html: $(printf '%s\n' "$h" | head -1)"
    [ "$(printf '%s\n' "$h" | header content-security-policy)" = "frame-ancestors $SITE_ORIGIN" ] &&
      ok "import.html: shown in a frame by $SITE_ORIGIN only" || ko "import.html: not 'frame-ancestors $SITE_ORIGIN': check _headers"
    m="'${MOVED_PATH:+$SITE_ORIGIN}'"; [ -n "$MOVED_PATH" ] || m=null
    printf '%s\n' "$config" | grep -q "^    movedFrom: $m," && ok "config.js: movedFrom $m" ||
      ko "config.js: movedFrom is not $m: deploy app again"
    if [ -n "$MOVED_PATH" ]; then
      loc=$(get "$APP_URL$MOVED_PATH/" | header location)
      case $loc in /|"$APP_URL") ok "$APP_URL$MOVED_PATH/ redirects to the app" ;;
        *) ko "$APP_URL$MOVED_PATH/: Location '$loc', expected /" ;; esac
    fi
  fi
  if [ -n "$NO_SITE" ]; then
    if [ -n "$MOVED_PATH" ]; then
      loc=$(get "$ORIGIN/$MOVED_PATH/" | header location)
      case $loc in "/$APP_PATH${APP_PATH:+/}"|"$APP_URL") ok "/$MOVED_PATH/ redirects to the app" ;;
        *) ko "/$MOVED_PATH/: Location '$loc', expected /$APP_PATH${APP_PATH:+/}" ;; esac
    fi
  else
    say "site $SITE_ORIGIN/"
    page=$(curl -s "$SITE_ORIGIN/")
    s=$(get "$SITE_ORIGIN/" | head -1 | tr -d '\r' | cut -d' ' -f2)
    [ "$s" = 200 ] && ok "index.html" || ko "$SITE_ORIGIN/: HTTP $s"
    if printf '%s\n' "$page" | grep -q "$SITE_APP_LINK" && [ "$SITE_APP_LINK/" != "$APP_URL" ]; then
      ko "index.html links to $SITE_APP_LINK, not to $APP_URL: deploy app again"
    else
      ok "index.html links to the app"
    fi
    if [ -n "$MOVED_PATH" ]; then
      moved=$(curl -s "$SITE_ORIGIN/$MOVED_PATH/")
      printf '%s\n' "$moved" | grep -qF "const APP = '$APP_URL';" && ok "/$MOVED_PATH/: the page of the former address, to $APP_URL" ||
        ko "/$MOVED_PATH/: not the page of the former address bringing the projects to $APP_URL"
      csp=$(get "$SITE_ORIGIN/$MOVED_PATH/" | header content-security-policy)
      case $csp in *frame-src*"$ORIGIN"*) ok "/$MOVED_PATH/ may show the app in a frame" ;;
        *) ko "/$MOVED_PATH/: its Content-Security-Policy does not let it show $ORIGIN in a frame (frame-src)" ;; esac
      loc=$(get "$SITE_ORIGIN/$MOVED_PATH/manual.html" | header location)
      [ "$loc" = "${APP_URL}manual.html" ] && ok "/$MOVED_PATH/manual.html redirects to the app's" ||
        ko "/$MOVED_PATH/manual.html: Location '$loc', expected ${APP_URL}manual.html"
    fi
    for route in $(sed -n "s/^    '\(.*\)': f[0-9]*,$/\1/p" "$SITE_OUT/site.js" 2>/dev/null); do
      s=$(get "$SITE_ORIGIN$route" | head -1 | tr -d '\r' | cut -d' ' -f2)
      [ "$s" != 404 ] && [ -n "$s" ] && ok "$route: HTTP $s (served by the Worker)" || ko "$route: HTTP ${s:-none}"
    done
    # The redirects of SITE_DIR/public/_redirects (FROM TO [STATUS]), but those
    # with a * or a :placeholder
    if [ -f "$SITE/public/_redirects" ]; then
      while read -r from to _; do
        case $from in ''|'#'*|*'*'*|*:*) continue ;; esac
        loc=$(get "$SITE_ORIGIN$from" | header location)
        case $loc in "$to"|"$SITE_ORIGIN$to") ok "$from redirects to $to" ;; *) ko "$from: Location '$loc', expected $to" ;; esac
      done < "$SITE/public/_redirects"
    fi
  fi

  # data URL [SHA256]: brotli-encoded (unless COMPRESS=none), readable by
  # the app, cached
  data() {
    h=$(get -H 'Accept-Encoding: br' -H "Origin: $ORIGIN" "$1")
    name=${1#"$DATA_URL"/}
    [ "$(printf '%s\n' "$h" | head -1 | tr -d '\r' | cut -d' ' -f2)" = 200 ] || { ko "$name: $(printf '%s\n' "$h" | head -1)"; return 0; }
    e=$(printf '%s\n' "$h" | header content-encoding)
    a=$(printf '%s\n' "$h" | header access-control-allow-origin)
    c=$(printf '%s\n' "$h" | header cf-cache-status)
    before=$fail fail=0
    [ "$COMPRESS" = none ] || [ "$e" = br ] || ko "$name: Content-Encoding '$e', expected br"
    if [ "$a" != '*' ]; then
      ko "$name: Access-Control-Allow-Origin '$a', expected *"
      # The bucket allows it, but the edge cached its answer to this origin
      # from before (files are cached by Origin, for a year)
      if [ "$c" = HIT ] && [ "$(get -H 'Accept-Encoding: br' -H "Origin: $ORIGIN" "$1?cors-check=$$" |
                             header access-control-allow-origin)" = '*' ]; then
        echo "     the bucket allows any origin, but the cache kept an answer from before setup:"
        echo "     purge the cache of $(printf '%s\n' "$DATA_URL" | sed -E 's|^https?://([^/]+).*|\1|') (deploy/README.md, \"When something fails\")"
      fi
    fi
    if [ -n "${2:-}" ] && [ "$(curl -s --compressed "$1" | sha256sum | cut -c1-64)" != "$2" ]; then
      ko "$name: contents differ from the local copy"
    fi
    [ $fail = 1 ] || ok "$name (cache: ${c:-none})"
    [ $before = 0 ] || fail=1
  }
  for name in $BUNDLES; do
    use "$name"
    say "bundle $ID, $DATA_URL"
    # What the deployed config.js says of it
    entry=$(printf '%s\n' "$config" | awk -v b="        '$B': {" '$0 == b { on = 1 } on { print } on && /^        \},/ { exit }')
    [ -n "$entry" ] && ok "config.js offers $B" || ko "config.js does not offer $B: deploy app again"
    fmt=$(printf '%s\n' "$entry" | sed -n "s|^ *format: '$DATA_URL/\(.*\)',|\1|p")
    if [ -z "$fmt" ]; then ko "no format of $B in config.js"
    elif [ -f "$BFMT" ] && [ "$fmt" = "$(format_name)" ]; then data "$DATA_URL/$fmt" "$(sha256sum < "$BFMT" | cut -c1-64)"
    else ko "config.js: format $fmt, not that of $BFMT: deploy app again"
    fi
    # LuaLaTeX: the LuaTeX format and caches made here
    lfmt=$(printf '%s\n' "$entry" | sed -n "s|^ *luatexFormat: '$DATA_URL/\(.*\)',|\1|p")
    ltar=$(printf '%s\n' "$entry" | sed -n "s|^ *luatexCache: '$DATA_URL/\(.*\)',|\1|p")
    if use_luatex; then
      if [ -f "$LFMT" ] && [ -f "$LTAR" ]; then
        luatex_names
        [ "$lfmt" = "$LFMT_NAME" ] && data "$DATA_URL/$lfmt" "$(sha256sum < "$LFMT" | cut -c1-64)" ||
          ko "config.js: LuaTeX format '$lfmt', not that of $LFMT: deploy app again"
        [ "$ltar" = "$LTAR_NAME" ] && data "$DATA_URL/$ltar" "$(sha256sum < "$LTAR" | cut -c1-64)" ||
          ko "config.js: LuaTeX caches '$ltar', not those of $LTAR: deploy app again"
      else
        ko "$B has LuaLaTeX, but no LuaTeX format was made here: run format"
      fi
    elif [ -n "$lfmt" ]; then
      ko "config.js offers LuaLaTeX with $B, which has no LuaTeX format here: deploy app again"
    fi
    list=$(curl -s --compressed "$DATA_URL/$ID.lst")
    if printf '%s\n' "$entry" | grep -qF "list: '$DATA_URL/$ID.lst',"; then data "$DATA_URL/$ID.lst"
    else ko "config.js: not the list of $ID: deploy app again"
    fi
    [ "$(printf '%s\n' "$list" | sed -n 1p)" = "# $ID $(bundle_sum) ~h" ] && ok "$ID.lst: this bundle, files as FILE~h" ||
      ko "$ID.lst: first line '$(printf '%s\n' "$list" | sed -n 1p)', expected '# $ID $(bundle_sum) ~h'"
    deps=$(printf '%s\n' "$entry" | sed -n "s|^ *deps: '$DATA_URL/\(.*\)',|\1|p")
    if [ -n "$deps" ]; then data "$DATA_URL/$deps"; else ko "no prefetch lists of $B in config.js"; fi
    # A file, from the folder its list says, with its sha256 on a first line
    folder=$(printf '%s\n' "$list" | awk '/^@/ { f = substr($0, 2) } $0 == "article.cls" { print f; exit }')
    if [ -z "$folder" ]; then ko "$ID.lst does not list article.cls"; continue; fi
    file=$DATA_URL/files/$folder/article.cls~h
    data "$file"
    head=$(curl -s --compressed "$file" | head -c 65 | tr -d '\n')
    case $head in *[!0-9a-f]*) served=plain ;; *) [ ${#head} = 64 ] && served=hashed || served=plain ;; esac
    [ "$served" = hashed ] && ok "files/$folder: with their sha256" || ko "files/$folder/article.cls~h: no sha256 on its first line"
    # Its first pack, if the list has packs, with its sha256 on a first line
    if printf '%s\n' "$list" | grep -q '^='; then
      pack=$DATA_URL/files/packs/$ID/0~h
      data "$pack"
      body=$(mktemp)
      curl -s --compressed "$pack" > "$body"
      [ "$(head -c 64 "$body")" = "$(tail -c +66 "$body" | sha256sum | cut -c1-64)" ] &&
        ok "files/packs/$ID: $(printf '%s\n' "$list" | grep -c '^=') packs, with their sha256" ||
        ko "files/packs/$ID/0~h: not its sha256 on its first line"
      rm -f "$body"
    fi
    # Right after it is filled, the cache may not answer yet: try a few times
    for i in 1 2 3 4 5; do
      c=$(get -H 'Accept-Encoding: br' "$file" | header cf-cache-status)
      [ "$c" != HIT ] || break
      sleep 1
    done
    [ "$c" = HIT ] && ok "bundle files are cached" || ko "$file: cf-cache-status '${c:-none}' on 5 more requests: add the cache rule"
  done
  [ $fail = 0 ] && say "all good: $APP_URL" || say "some checks failed"
  return $fail
}

# --- release: everything, checked first

release() {
  problems=0 warnings=0
  bad()  { echo "  FAIL $*"; problems=$((problems + 1)); }
  warn() { echo "  warn $*"; warnings=$((warnings + 1)); }

  say "configuration ($CONF)"
  cat <<EOF
  APP_URL         $APP_URL
  SITE_URL        $(if [ -n "$NO_SITE" ]; then echo "none (no site)"; else echo "${SITE_URL:-(the app's host: $ORIGIN/)}${SPLIT:+, Worker $SITE_WORKER_NAME}"; fi)
  MOVED_FROM      ${MOVED_FROM:-(none)}
  DATA_URL        $DATA_URL
  BUCKET          $BUCKET (rclone: $REMOTE)
  BUNDLES         $BUNDLES
  DEFAULT_BUNDLE  $DEFAULT_BUNDLE
  BUNDLES_DIR     $BUNDLES_DIR
  DATABASE_NAME   ${DATABASE_NAME:-(none: no feedback form)}${DATABASE_ID:+ ($DATABASE_ID)}
  WORKER_NAME     $WORKER_NAME (zone $ZONE)
  ZONE_ID         ${ZONE_ID:-(not set)}
  ENGINE_BUILD    $ENGINE_BUILD
  OUT             $OUT
  WRANGLER        $WRANGLER
  build           make -C driver profile-retcon NO_NATIVE= NO_WASM=; make -C ocaml
EOF

  say "source"
  if git -C "$REPO" rev-parse --git-dir > /dev/null 2>&1; then
    echo "  $(git -C "$REPO" log -1 --format='%h %s')"
    dirty=$(git -C "$REPO" status --porcelain --untracked-files=no)
    if [ -n "$dirty" ]; then
      warn "uncommitted changes, deployed as they are:"
      printf '%s\n' "$dirty" | sed 's/^/         /'
    fi
  else
    warn "$REPO is not a git repository"
  fi

  # Settings and keys belong outside the repository
  for f in "$CONF" ${RCLONE_CONFIG:-}; do
    if git -C "$(dirname "$f")" ls-files --error-unmatch "$(basename "$f")" > /dev/null 2>&1; then
      warn "$f is in a git repository: check that it is private (deploy/README.md)"
    fi
  done

  say "tools and logins"
  for t in make dune emcc pkg-config rclone brotli curl rsync sha256sum awk python3 node tar; do
    command -v "$t" > /dev/null 2>&1 || bad "$t not found"
  done
  set -- $WRANGLER
  command -v "$1" > /dev/null 2>&1 || bad "$1 not found (WRANGLER=$WRANGLER)"
  if who=$($WRANGLER whoami 2>&1) && ! printf '%s\n' "$who" | grep -qi 'not authenticated'; then
    echo "  ok   wrangler: $(printf '%s\n' "$who" | grep -oiE '[^ ]+@[^ ]+|account[^|]*' | head -1)"
  else
    bad "wrangler is not logged in: $WRANGLER login"
  fi
  if root=$(rclone lsf "$REMOTE" --max-depth 1 2> /dev/null); then
    echo "  ok   rclone reads $REMOTE"
    list_top
    # The layouts before bundles had names, and revisions
    old=$(printf '%s\n' "$root" | grep -xE 'v[0-9]+/|v[0-9]+\.lst|formats/|[^/]*\.(lst|sums|deps|fmt)' | tr '\n' ' ')
    if [ -n "$old" ]; then
      echo "  note $REMOTE holds files of a former layout ($old), which this app does not read:"
      echo "       once it is deployed, they can be deleted (deploy/README.md)"
    fi
  else
    bad "rclone cannot read $REMOTE: run setup first, or check the remote $RCLONE_REMOTE"
  fi

  if [ -n "$DATABASE_NAME" ]; then
    $WRANGLER d1 info "$DATABASE_NAME" > /dev/null 2>&1 && echo "  ok   database $DATABASE_NAME" ||
      bad "database $DATABASE_NAME not found: $WRANGLER d1 create $DATABASE_NAME"
  fi
  if [ -n "$NO_SITE" ]; then
    say "no site, the app on $APP_URL"
    [ -z "$MOVED_PATH" ] || echo "  /$MOVED_PATH/ redirected to the app"
  else
    say "site $SITE on $SITE_ORIGIN/, the app on $APP_URL"
    echo "  public/: $(find "$SITE/public" -type f | wc -l) files; functions: $(cd "$SITE" && find functions -name '*.js' 2>/dev/null | tr '\n' ' ')"
    [ ! -f "$SITE/public/_redirects" ] || echo "  redirects: $(grep -vc '^\s*\(#\|$\)' "$SITE/public/_redirects") ($SITE/public/_redirects)"
  fi
  if [ -n "$NO_SITE" ]; then
    echo "  The Worker serves all of $APP_HOST"
  elif [ -z "$SPLIT" ]; then
    echo "  The Worker serves all of $APP_HOST: a custom domain of another project (Pages) must be removed first (deploy/README.md)"
  else
    echo "  $WORKER_NAME serves all of $APP_HOST, $SITE_WORKER_NAME all of $SITE_HOST: if $SITE_HOST is the custom domain"
    echo "  of another Worker (the app's, before it had a host of its own), wrangler asks to move it: yes (deploy/README.md)"
    [ -z "$MOVED_PATH" ] || echo "  /$MOVED_PATH/: the page bringing the projects of each browser to $APP_URL (deploy/moved.html)"
    echo "  setup again, if the bucket does not let any origin read it yet (CORS)"
  fi

  case " $BUNDLES " in *" $DEFAULT_BUNDLE "*) ;; *) bad "DEFAULT_BUNDLE $DEFAULT_BUNDLE is not one of BUNDLES" ;; esac
  for name in $BUNDLES; do
    use "$name"
    say "bundle $ID"
    case $B in *[!A-Za-z0-9._-]*) bad "$B: a bundle name has letters, digits, '.', '_' and '-' only"; continue ;; esac
    title=$(toml title)
    [ -n "$title" ] && echo "  $title (bundles.toml)" || bad "$B is not in bundles/bundles.toml (or has no title)"
    if [ ! -f "$BDIR/SHA256SUM" ]; then
      bad "$BDIR: no bundle there (bundles/build.py $B)"
      continue
    fi
    sum=$(bundle_sum)
    echo "  $BDIR, SHA256SUM $(printf '%s' "$sum" | cut -c1-16)"
    expected=$(toml bundle_sha256)
    [ -z "$expected" ] || [ "$expected" = "$sum" ] ||
      warn "SHA256SUM differs from bundles.toml ($(printf '%s' "$expected" | cut -c1-16)): not the bundle it describes"
    if [ -n "$LISTED" ]; then
      state=$(bucket_state)
      case $state in
        same) echo "  in the bucket already${RECHECK:+: RECHECK, every file compared again}" ;;
        other) bad "$REMOTE/$ID.lst is that of another bundle: a deployed revision does not change, give this one the next revision in bundles.toml" ;;
        none) echo "  to upload: compressed (15-20 minutes for a whole bundle), without the files of the bundles and revisions before it" ;;
      esac
      later=$(later_revisions)
      [ -z "$later" ] || warn "the bucket has later revisions of $B ($later): projects would go back to v$R"
    fi
    if [ -f "$BDEPS" ]; then
      echo "  prefetch lists $BDEPS ($(grep -vc '^#' "$BDEPS") lists)"
    else
      warn "no prefetch lists $BDEPS: make-prefetch.py (the app then downloads files one at a time)"
    fi
    if format_fresh; then
      echo "  format made from it and this engine; made again if the build changes the engine"
    else
      echo "  format to make after the build (about a minute)"
    fi
    if ! has_luatex; then
      echo "  no LuaLaTeX: the bundle has no luaotfload-main.lua (built without the Lua files)"
    elif ! luatex_engine; then
      warn "the bundle has LuaLaTeX, but $ENGINE_BUILD has no LuaTeX engine yet (LUATEX_native, LUATEX_wasm): XeLaTeX only, unless the build makes it"
    elif luatex_fresh; then
      echo "  LuaLaTeX: its format made from it and this engine"
    else
      echo "  LuaLaTeX: its format and the caches of luaotfload to make after the build (a minute or two)"
    fi
  done

  say "steps: build, bundle, format, app, check"
  if [ $problems -gt 0 ]; then
    say "$problems problem(s), $warnings warning(s): stopping"
    exit 1
  fi
  [ $warnings -eq 0 ] || echo "  $warnings warning(s) above"
  [ -z "$DRY" ] || { echo "  -n: stopping here"; exit 0; }
  if [ -z "$YES" ]; then
    [ -r /dev/tty ] || { echo "$0: no terminal to confirm: use -y" >&2; exit 1; }
    printf 'Deploy? [y/N] '
    read -r answer < /dev/tty
    case $answer in y|Y|yes) ;; *) echo "stopped"; exit 1 ;; esac
  fi

  build_engine
  bundle
  format
  app
  status=0
  check || status=$?

  say "summary"
  printf '%s' "$DONE" | sed 's/^/  /'
  [ $warnings -eq 0 ] || echo "  $warnings warning(s) before starting, see above"
  [ $status -eq 0 ] && echo "  checks passed: $APP_URL" || echo "  some checks FAILED, see above"
  return $status
}

DONE= BUILT=
for command; do
  case $command in
    setup|bundle|format|app|site|check|release) $command ;;
    *) usage ;;
  esac
done
