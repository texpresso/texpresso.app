#!/bin/sh
# Deploy texpresso on Cloudflare: the app as a Worker serving static
# assets, the bundle and the format in an R2 bucket with its own domain.
#
# Usage: deploy.sh [-y] [-n] CONF COMMAND...
#   release everything after setup, checked first: prints the
#           configuration and what will be done, checks the tools, the
#           logins and the bundle, builds the engine, makes the format
#           again when the engine or the bundle changed, then runs
#           bundle, format, app and check; it asks before starting
#           (-y: do not ask, -n: stop after printing)
#   setup   create the bucket and let the app read it (CORS)     once
#   bundle  compress the bundle, upload it with its file list     per bundle version
#   format  upload the format                                     per change of the engine
#   app     build the app and deploy it                           per change of the app
#   check   fetch what a browser would and check the headers
#
# CONF is a shell file setting (see deploy.conf.example), in which $CONF_DIR
# is its directory:
#   APP_URL         address of the app, e.g. https://example.com/tex/
#   DATA_URL        public address of the bucket, e.g. https://data.example.com
#   BUCKET          name of the R2 bucket
#   BUNDLE_VERSION  prefix of the bundle in the bucket (default v1); upload a
#                   changed bundle under a new one, files are cached forever
#   WORKER_NAME     name of the Worker (default texpresso)
#   ZONE            Cloudflare zone of the app (default: the last two labels
#                   of its host name)
#   ZONE_ID         id of the zone of DATA_URL: setup then connects the
#                   bucket to that domain (otherwise, do it in the dashboard)
#   EXTRA_ORIGINS   other origins allowed to read the bucket, e.g.
#                   "http://localhost:8000" to try a local app on it
#   RCLONE_REMOTE   rclone remote of R2 (default r2)
#   BUNDLE_DIR      the bundle (default: bundle-2026/ at the top of the repository)
#   FORMAT          the format (default: txetex.fmt next to this script)
#   BUNDLE_HASHED   1 (default): each bundle file starts with its sha256,
#                   checked by the app, so that a body cut short is not
#                   taken for the file; 0: plain files, as uploaded before.
#                   A version of the bundle holds one kind only
#   DEPS            the prefetch lists (default: BUNDLE_DIR.deps, see
#                   make-prefetch.py)
#   ENGINE_BUILD    the engine build to deploy (default: ../build/release)
#   OUT             working directory (default: ../build/deploy)
#   WRANGLER        how to run wrangler (default: npx --yes wrangler@4)
#   RECHECK         set: bundle compresses and uploads again every file that
#                   changed, instead of trusting what earlier runs recorded
#                   (minutes for the compressed copy, more for the bucket)
#
# Bucket layout:
#   BUNDLE_VERSION/NAME          the bundle files
#   BUNDLE_VERSION.lst           their names
#   BUNDLE_VERSION-HASH.deps     what to download together, named by contents
#   format/txetex-HASH.fmt       the formats, named by their contents

set -eu
usage() { sed -n '2,/^$/s/^# \{0,1\}//p' "$0" >&2; exit 2; }
YES= DRY=
while getopts yn opt; do
  case $opt in y) YES=1 ;; n) DRY=1 ;; *) usage ;; esac
done
shift $((OPTIND - 1))
[ $# -ge 2 ] || usage

HOST=$(cd "$(dirname "$0")" && pwd)
ENGINE=$(dirname "$HOST")
REPO=$(dirname "$ENGINE")

CONF=$1; shift
[ -f "$CONF" ] || { echo "$0: $CONF: no such file" >&2; exit 1; }
# The configuration can refer to files next to it as $CONF_DIR/...
CONF_DIR=$(cd "$(dirname "$CONF")" && pwd)
. "$CONF_DIR/$(basename "$CONF")"

: "${APP_URL:?APP_URL is not set}" "${DATA_URL:?DATA_URL is not set}" "${BUCKET:?BUCKET is not set}"
BUNDLE_VERSION=${BUNDLE_VERSION:-v1}
WORKER_NAME=${WORKER_NAME:-texpresso}
RCLONE_REMOTE=${RCLONE_REMOTE:-r2}
BUNDLE_DIR=${BUNDLE_DIR:-$REPO/bundle-2026}
FORMAT=${FORMAT:-$HOST/txetex.fmt}
DEPS=${DEPS:-${BUNDLE_DIR%/}.deps}
BUNDLE_HASHED=${BUNDLE_HASHED:-1}
[ "$BUNDLE_HASHED" != 0 ] || BUNDLE_HASHED=
ENGINE_BUILD=${ENGINE_BUILD:-$ENGINE/build/release}
OUT=${OUT:-$ENGINE/build/deploy}
WRANGLER=${WRANGLER:-npx --yes wrangler@4}
EXTRA_ORIGINS=${EXTRA_ORIGINS:-}
ZONE_ID=${ZONE_ID:-}

# https://example.com/tex/ → origin https://example.com, host example.com, path tex
APP_URL=${APP_URL%/}/
DATA_URL=${DATA_URL%/}
ORIGIN=$(printf '%s\n' "$APP_URL" | sed -E 's|^(https?://[^/]+).*|\1|')
APP_HOST=${ORIGIN#*://}
APP_PATH=${APP_URL#"$ORIGIN"/}; APP_PATH=${APP_PATH%/}
ZONE=${ZONE:-$(printf '%s\n' "${APP_HOST%:*}" | awk -F. '{ print (NF > 1 ? $(NF-1) "." : "") $NF }')}

BUNDLE_URL=$DATA_URL/$BUNDLE_VERSION/
LIST_URL=$DATA_URL/$BUNDLE_VERSION.lst
REMOTE=$RCLONE_REMOTE:$BUCKET
IMMUTABLE='Cache-Control: public, max-age=31536000, immutable'
# Uploads use --s3-no-check-bucket: setup creates the bucket, and a token
# for objects only may not create buckets, which rclone otherwise tries

mkdir -p "$OUT"
say() { printf '\n== %s\n' "$*"; }

# The compressed copy of the bundle: one per bundle and kind of files
br_dir() {
  echo "$OUT/$(basename "$(realpath "$BUNDLE_DIR")")${BUNDLE_HASHED:+-hashed}-br"
}

# The kind of files under BUNDLE_VERSION in the bucket: hashed, plain or
# none (from article.cls)
remote_kind() {
  rclone cat --s3-no-check-bucket "$REMOTE/$BUNDLE_VERSION/article.cls" > "$OUT/sample" 2>/dev/null || : > "$OUT/sample"
  # Stored compressed, or as is
  head=$({ brotli -dc < "$OUT/sample" 2>/dev/null || cat "$OUT/sample"; } | head -c 65 | tr -d '\n')
  case $head in
    '') echo none ;;
    *[!0-9a-f]*) echo plain ;;
    *) [ ${#head} = 64 ] && echo hashed || echo plain ;;
  esac
}
wanted_kind() { [ -n "$BUNDLE_HASHED" ] && echo hashed || echo plain; }

# The name of the prefetch lists in the bucket, from their contents (none
# without the file)
deps_name() {
  [ -f "$DEPS" ] && echo "$BUNDLE_VERSION-$(sha256sum "$DEPS" | cut -c1-16).deps" || true
}

# The name of the format in the bucket, from its contents
format_name() {
  [ -f "$FORMAT" ] || { echo "$0: $FORMAT missing: make format in engine/" >&2; exit 1; }
  echo "format/txetex-$(sha256sum "$FORMAT" | cut -c1-16).fmt"
}

setup() {
  say "bucket $BUCKET"
  $WRANGLER r2 bucket info "$BUCKET" > /dev/null 2>&1 || $WRANGLER r2 bucket create "$BUCKET"

  say "CORS: $ORIGIN $EXTRA_ORIGINS may read the bucket"
  origins=$(for o in $ORIGIN $EXTRA_ORIGINS; do printf '"%s",' "$o"; done)
  cat > "$OUT/cors.json" <<EOF
{ "rules": [ { "allowed": { "origins": [${origins%,}], "methods": ["GET", "HEAD"] },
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

Left to do in the dashboard, once (see DEPLOY.md):
  a cache rule making $data_host eligible for cache
EOF
}

bundle() {
  # One compressed copy per bundle: their files all date from 1970, so an
  # older bundle's copy would look up to date
  br=$(br_dir)
  # A version holds one kind of files: the app reads them all the same way
  kind=$(remote_kind)
  if [ "$kind" != none ] && [ "$kind" != "$(wanted_kind)" ]; then
    echo "$0: $REMOTE/$BUNDLE_VERSION holds $kind files, and BUNDLE_HASHED asks for $(wanted_kind) ones:" >&2
    echo "  set a new BUNDLE_VERSION (e.g. v2), or BUNDLE_HASHED=$([ -n "$BUNDLE_HASHED" ] && echo 0 || echo 1) to keep this one" >&2
    exit 1
  fi
  # Checking that every file of the copy is up to date takes minutes: skip
  # it when the copy was completed from this bundle (its SHA256SUM, see
  # make-bundle.py), unless RECHECK is set
  sum=$(cat "$BUNDLE_DIR/SHA256SUM" 2>/dev/null || true)
  if [ -z "${RECHECK:-}" ] && [ -n "$sum" ] && [ "$(cat "$br.done" 2>/dev/null)" = "$sum" ] &&
     [ -f "$br.br.lst" ] && [ -f "$br.raw.lst" ]; then
    say "$br: compressed from this bundle already (RECHECK=1 to check every file)"
  else
    say "compressing $BUNDLE_DIR"
    rm -f "$br.done"
    HASHED=$BUNDLE_HASHED "$HOST/compress-bundle.sh" "$BUNDLE_DIR" "$br"
    [ -z "$sum" ] || echo "$sum" > "$br.done"
  fi

  # Uploading compares every file with the bucket, twice: skip it when the
  # same files were uploaded there already (remove the stamp to force it)
  stamp=$OUT/uploaded-$(printf '%s' "$BUCKET-$BUNDLE_VERSION" | tr -c 'A-Za-z0-9._-' _)
  fingerprint=$( (echo "$REMOTE/$BUNDLE_VERSION"
    cd "$br" && find . -type f -printf '%P %s %T@\n' | LC_ALL=C sort) | sha256sum | cut -c1-64)
  if [ -z "${RECHECK:-}" ] && [ "$(cat "$stamp" 2>/dev/null)" = "$fingerprint" ]; then
    say "$REMOTE/$BUNDLE_VERSION: these files were uploaded already (RECHECK=1 to check every file)"
    DONE="${DONE}bundle  already in $REMOTE/$BUNDLE_VERSION
"
  else
    say "uploading to $REMOTE/$BUNDLE_VERSION"
    rm -f "$stamp"
    status=0
    BUNDLE="$br" "$HOST/upload-bundle.sh" "$REMOTE/$BUNDLE_VERSION" "${BUNDLE_URL%/}" "$ORIGIN" || status=$?
    case $status in
      0) DONE="${DONE}bundle  uploaded to $REMOTE/$BUNDLE_VERSION
" ;;
      # The files are there: remembered, the checks of check say more
      3) DONE="${DONE}bundle  uploaded to $REMOTE/$BUNDLE_VERSION, but $BUNDLE_URL does not serve them as expected (see above)
"
         echo "$0: uploaded, but $BUNDLE_URL does not serve the files as expected (see above)" >&2 ;;
      *) exit "$status" ;;
    esac
    echo "$fingerprint" > "$stamp"
  fi

  say "file list $BUNDLE_VERSION.lst"
  LC_ALL=C sort "$br.br.lst" "$br.raw.lst" > "$OUT/$BUNDLE_VERSION.lst"
  brotli -q 11 -f -o "$OUT/$BUNDLE_VERSION.lst.br" "$OUT/$BUNDLE_VERSION.lst"
  rclone copyto "$OUT/$BUNDLE_VERSION.lst.br" "$REMOTE/$BUNDLE_VERSION.lst" --s3-no-check-bucket \
    --header-upload 'Content-Encoding: br' --header-upload 'Content-Type: text/plain; charset=utf-8' \
    --header-upload "$IMMUTABLE"

  deps=$(deps_name)
  if [ -z "$deps" ]; then
    say "no prefetch lists ($DEPS): the app downloads files one at a time"
  elif [ -n "$(rclone lsf "$REMOTE/$deps" 2>/dev/null)" ]; then
    say "prefetch lists $deps: already uploaded"
  else
    say "prefetch lists $deps"
    brotli -q 11 -f -o "$OUT/deps.br" "$DEPS"
    rclone copyto "$OUT/deps.br" "$REMOTE/$deps" --s3-no-check-bucket \
      --header-upload 'Content-Encoding: br' --header-upload 'Content-Type: text/plain; charset=utf-8' \
      --header-upload "$IMMUTABLE"
  fi
}

format() {
  fmt=$(format_name)
  if [ -n "$(rclone lsf "$REMOTE/$fmt" 2>/dev/null)" ]; then
    say "format $fmt: already uploaded"
    DONE="${DONE}format  $fmt already uploaded
"
  else
    say "format $fmt"
    brotli -q 11 -f -o "$OUT/format.br" "$FORMAT"
    rclone copyto "$OUT/format.br" "$REMOTE/$fmt" --s3-no-check-bucket \
      --header-upload 'Content-Encoding: br' --header-upload 'Content-Type: application/octet-stream' \
      --header-upload "$IMMUTABLE"
    DONE="${DONE}format  $fmt uploaded
"
  fi
}

app() {
  # The format the app will load; upload it with the format command
  fmt=$(format_name)

  say "building $OUT/app"
  site=$OUT/app/assets
  dir=$site${APP_PATH:+/$APP_PATH}
  rm -rf "$OUT/app"
  mkdir -p "$dir"
  rsync -a --exclude '*.map' --exclude build.sh \
    "$HOST/index.html" "$HOST/worker.js" "$HOST/main.tex" "$HOST/favicon.svg" \
    "$HOST/sw.js" "$HOST/manifest.webmanifest" "$HOST/icons" \
    "$HOST/renderer" "$HOST/ui" "$HOST/vendor" "$dir/"
  for f in dxetex-bin.js dxetex-bin.wasm dxetex-bin-jspi.js dxetex-bin-jspi.wasm; do
    cp -L "$ENGINE_BUILD/$f" "$dir/$f"
  done

  # config.js with the addresses of this deployment
  deps=$(deps_name)
  awk -v bundle="$BUNDLE_URL" -v list="$LIST_URL" -v format="$DATA_URL/$fmt" \
      -v deps="${deps:+$DATA_URL/$deps}" -v hashed="${BUNDLE_HASHED:+true}" '
    /^    bundle: /     { printf "    bundle: \x27%s\x27,\n", bundle; next }
    /^    bundleList: / { printf "    bundleList: \x27%s\x27,\n", list; next }
    /^    bundleDeps: / { printf "    bundleDeps: \x27%s\x27,\n", deps; next }
    /^    bundleHashed: / { printf "    bundleHashed: %s,\n", hashed ? hashed : "false"; next }
    /^    format: /     { printf "    format: \x27%s\x27,\n", format; next }
    { print }' "$HOST/config.js" > "$dir/config.js"

  # SharedArrayBuffer and JSPI need a cross-origin isolated page
  cat > "$site/_headers" <<EOF
/${APP_PATH:+$APP_PATH/}*
  Cross-Origin-Opener-Policy: same-origin
  Cross-Origin-Embedder-Policy: require-corp
EOF

  # Runs for addresses that are not assets: signalling for shared projects
  cp "$HOST/cloudflare/worker.js" "$OUT/app/worker.js"

  if [ -n "$APP_PATH" ]; then
    routes="{ \"pattern\": \"$APP_HOST/$APP_PATH\", \"zone_name\": \"$ZONE\" },
    { \"pattern\": \"$APP_HOST/$APP_PATH/*\", \"zone_name\": \"$ZONE\" }"
  else
    routes="{ \"pattern\": \"$APP_HOST\", \"custom_domain\": true }"
  fi
  cat > "$OUT/app/wrangler.jsonc" <<EOF
{
  "name": "$WORKER_NAME",
  "main": "worker.js",
  "compatibility_date": "2026-10-01",
  "workers_dev": false,
  "assets": { "directory": "assets", "html_handling": "auto-trailing-slash", "not_found_handling": "none" },
  "durable_objects": { "bindings": [ { "name": "ROOMS", "class_name": "Room" } ] },
  "migrations": [ { "tag": "v1", "new_sqlite_classes": [ "Room" ] } ],
  "routes": [
    $routes
  ]
}
EOF
  echo "$(find "$site" -type f | wc -l) files, $(du -sh "$site" | cut -f1)"

  say "deploying $WORKER_NAME on $APP_URL"
  (cd "$OUT/app" && $WRANGLER deploy)
  version=$(git -C "$REPO" describe --always --dirty 2>/dev/null || echo "no git")
  DONE="${DONE}app     deployed on $APP_URL ($version)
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
  [ "$(printf '%s\n' "$h" | header cross-origin-opener-policy)" = same-origin ] && ok "COOP" || ko "Cross-Origin-Opener-Policy missing"
  [ "$(printf '%s\n' "$h" | header cross-origin-embedder-policy)" = require-corp ] && ok "COEP" || ko "Cross-Origin-Embedder-Policy missing"
  if [ -n "$APP_PATH" ]; then
    loc=$(get "${APP_URL%/}" | header location)
    case $loc in */"$APP_PATH"/) ok "${APP_URL%/} redirects to $loc" ;; *) ko "${APP_URL%/} does not redirect to $APP_URL" ;; esac
  fi
  for f in dxetex-bin.wasm dxetex-bin-jspi.wasm; do
    t=$(get "$APP_URL$f" | header content-type)
    [ "$t" = application/wasm ] && ok "$f: $t" || ko "$f: Content-Type '$t', expected application/wasm"
  done
  config=$(curl -s "${APP_URL}config.js")
  fmt=$(printf '%s\n' "$config" | sed -n "s/^ *format: '\(.*\)',/\1/p")
  printf '%s\n' "$config" | grep -qF "$BUNDLE_URL" && ok "config.js: bundle at $BUNDLE_URL" || ko "config.js does not point to $BUNDLE_URL"
  # Signalling for shared projects: a WebSocket handshake (HTTP/1.1, as
  # browsers do)
  code=$(curl -s --http1.1 -o /dev/null -w '%{http_code}' --max-time 5 -H 'Connection: Upgrade' -H 'Upgrade: websocket' \
    -H 'Sec-WebSocket-Version: 13' -H 'Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==' "${APP_URL}signal/deploy-check")
  [ "$code" = 101 ] && ok "signal/: WebSocket accepted" || ko "signal/: HTTP $code, expected 101 (WebSocket)"

  say "data $DATA_URL"
  # data URL [SHA256]: brotli-encoded, readable by the app, cached
  data() {
    h=$(get -H 'Accept-Encoding: br' -H "Origin: $ORIGIN" "$1")
    name=${1#"$DATA_URL"/}
    [ "$(printf '%s\n' "$h" | head -1 | tr -d '\r' | cut -d' ' -f2)" = 200 ] || { ko "$name: $(printf '%s\n' "$h" | head -1)"; return 0; }
    e=$(printf '%s\n' "$h" | header content-encoding)
    a=$(printf '%s\n' "$h" | header access-control-allow-origin)
    c=$(printf '%s\n' "$h" | header cf-cache-status)
    before=$fail fail=0
    [ "$e" = br ] || ko "$name: Content-Encoding '$e', expected br"
    [ "$a" = "$ORIGIN" ] || [ "$a" = '*' ] || ko "$name: Access-Control-Allow-Origin '$a', expected $ORIGIN"
    if [ -n "${2:-}" ] && [ "$(curl -s --compressed "$1" | sha256sum | cut -c1-64)" != "$2" ]; then
      ko "$name: contents differ from $FORMAT"
    fi
    [ $fail = 1 ] || ok "$name (cache: ${c:-none})"
    [ $before = 0 ] || fail=1
  }
  [ -n "$fmt" ] && data "$fmt" "$(sha256sum "$FORMAT" | cut -c1-64)" || ko "no format in config.js"
  data "$LIST_URL"
  deps=$(deps_name)
  if [ -n "$deps" ]; then data "$DATA_URL/$deps"; else ko "no prefetch lists ($DEPS)"; fi
  data "${BUNDLE_URL}article.cls"
  # The files are of the kind config.js says
  head=$(curl -s --compressed "${BUNDLE_URL}article.cls" | head -c 65 | tr -d '\n')
  case $head in *[!0-9a-f]*) served=plain ;; *) [ ${#head} = 64 ] && served=hashed || served=plain ;; esac
  expected=plain; printf '%s\n' "$config" | grep -q '^ *bundleHashed: true' && expected=hashed
  [ "$served" = "$expected" ] && ok "bundle files: $served, as config.js says" ||
    ko "bundle files are $served, config.js expects $expected: deploy app again"
  # Right after it is filled, the cache may not answer yet: try a few times
  for i in 1 2 3 4 5; do
    c=$(get -H 'Accept-Encoding: br' "${BUNDLE_URL}article.cls" | header cf-cache-status)
    [ "$c" != HIT ] || break
    sleep 1
  done
  [ "$c" = HIT ] && ok "bundle files are cached" || ko "${BUNDLE_URL}article.cls: cf-cache-status '${c:-none}' on 5 more requests: add the cache rule"
  [ $fail = 0 ] && say "all good: $APP_URL" || say "some checks failed"
  return $fail
}

# --- release: everything, checked first

# The engine profile built for ENGINE_BUILD (engine/build/PROFILE)
PROFILE=$(basename "$ENGINE_BUILD")
FORMAT_ENGINE=$ENGINE/build/release/dxetex-bin.exe
FORMAT_STAMP=$OUT/format.stamp

# What the format is made from: the engine generating it, and the bundle
format_key() {
  printf '%s %s %s\n' "$(sha256sum < "$FORMAT_ENGINE" | cut -c1-64)" \
    "$(cat "$BUNDLE_DIR/SHA256SUM")" "$FORMAT"
}

format_fresh() {
  [ -f "$FORMAT" ] && [ -f "$FORMAT_ENGINE" ] && [ -f "$FORMAT_STAMP" ] &&
    [ "$(cat "$FORMAT_STAMP")" = "$(format_key)" ]
}

release() {
  problems=0 warnings=0
  bad()  { echo "  FAIL $*"; problems=$((problems + 1)); }
  warn() { echo "  warn $*"; warnings=$((warnings + 1)); }

  say "configuration ($CONF)"
  cat <<EOF
  APP_URL         $APP_URL
  DATA_URL        $DATA_URL
  BUCKET          $BUCKET (rclone: $REMOTE)
  BUNDLE_VERSION  $BUNDLE_VERSION -> $BUNDLE_URL
  BUNDLE_HASHED   ${BUNDLE_HASHED:-0}
  WORKER_NAME     $WORKER_NAME (zone $ZONE)
  ZONE_ID         ${ZONE_ID:-(not set)}
  EXTRA_ORIGINS   ${EXTRA_ORIGINS:-(none)}
  BUNDLE_DIR      $BUNDLE_DIR
  FORMAT          $FORMAT
  DEPS            $DEPS
  ENGINE_BUILD    $ENGINE_BUILD (profile $PROFILE)
  OUT             $OUT
  WRANGLER        $WRANGLER
  build           make -C engine profile-$PROFILE NO_NATIVE= NO_WASM= NATIVE_DCE=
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
      warn "$f is in a git repository: check that it is private (DEPLOY.md)"
    fi
  done

  say "tools and logins"
  for t in make emcc pkg-config rclone brotli curl rsync sha256sum awk; do
    command -v "$t" > /dev/null 2>&1 || bad "$t not found"
  done
  set -- $WRANGLER
  command -v "$1" > /dev/null 2>&1 || bad "$1 not found (WRANGLER=$WRANGLER)"
  if who=$($WRANGLER whoami 2>&1) && ! printf '%s\n' "$who" | grep -qi 'not authenticated'; then
    echo "  ok   wrangler: $(printf '%s\n' "$who" | grep -oiE '[^ ]+@[^ ]+|account[^|]*' | head -1)"
  else
    bad "wrangler is not logged in: $WRANGLER login"
  fi
  if rclone lsf "$REMOTE" --max-depth 1 > /dev/null 2>&1; then
    echo "  ok   rclone reads $REMOTE"
  else
    bad "rclone cannot read $REMOTE: run setup first, or check the remote $RCLONE_REMOTE"
  fi

  say "bundle"
  if [ ! -d "$BUNDLE_DIR" ]; then
    bad "$BUNDLE_DIR missing (see make-bundle.py)"
  elif [ ! -f "$BUNDLE_DIR/SHA256SUM" ]; then
    bad "$BUNDLE_DIR/SHA256SUM missing: not a bundle made by make-bundle.py"
  else
    files=$(cd "$BUNDLE_DIR" && find . -maxdepth 1 \( -type f -o -xtype f \) -printf '%P\n' | LC_ALL=C sort)
    echo "  $(printf '%s\n' "$files" | wc -l) files, SHA256SUM $(cut -c1-16 "$BUNDLE_DIR/SHA256SUM")"
    if [ "$files" = "$(LC_ALL=C sort "$HOST/bundle.lst")" ]; then
      echo "  ok   engine/host/bundle.lst lists them"
    else
      warn "engine/host/bundle.lst does not list these files (the local app uses it; the deployed app uses the list uploaded with the bundle)"
    fi
    br=$(br_dir)
    kind=$(remote_kind)
    if [ "$kind" != none ] && [ "$kind" != "$(wanted_kind)" ]; then
      bad "$REMOTE/$BUNDLE_VERSION holds $kind files, BUNDLE_HASHED asks for $(wanted_kind): set a new BUNDLE_VERSION"
    else
      echo "  files with their sha256: ${BUNDLE_HASHED:+yes}${BUNDLE_HASHED:-no} (BUNDLE_HASHED)"
    fi
    stamp=$OUT/uploaded-$(printf '%s' "$BUCKET-$BUNDLE_VERSION" | tr -c 'A-Za-z0-9._-' _)
    if [ -n "${RECHECK:-}" ]; then
      echo "  RECHECK: every file compared again with $br and $REMOTE/$BUNDLE_VERSION"
    elif [ -f "$stamp" ] && [ "$(cat "$br.done" 2>/dev/null)" = "$(cat "$BUNDLE_DIR/SHA256SUM")" ]; then
      echo "  uploaded to $REMOTE/$BUNDLE_VERSION before: skipped (RECHECK=1 to check every file)"
    elif [ -f "$stamp" ]; then
      echo "  uploaded to $REMOTE/$BUNDLE_VERSION before: the compressed copy is checked again"
    elif [ -d "$br" ]; then
      echo "  to upload to $REMOTE/$BUNDLE_VERSION; compressed copy in $br (resumed)"
    else
      echo "  to compress (15-20 minutes) and upload to $REMOTE/$BUNDLE_VERSION"
    fi
  fi

  if [ -f "$DEPS" ]; then
    echo "  prefetch lists $DEPS ($(grep -vc '^#' "$DEPS") lists)"
  else
    warn "no prefetch lists $DEPS: make-prefetch.py (the app then downloads files one at a time)"
  fi

  say "format"
  if format_fresh; then
    echo "  $FORMAT made from this bundle and engine; made again if the build changes the engine"
  else
    echo "  $FORMAT to make again after the build (about a minute)"
  fi

  say "steps: build, format if needed, bundle, format upload, app, check"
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

  say "building the engine ($PROFILE)"
  make -C "$ENGINE" -j"$(nproc)" "profile-$PROFILE" NO_NATIVE= NO_WASM= NATIVE_DCE=
  # The engine making the format (a target of the engine's Makefile)
  make -C "$ENGINE" -j"$(nproc)" build/release/dxetex-bin.exe NO_NATIVE= NO_WASM=y NATIVE_DCE=

  if format_fresh; then
    say "format: up to date"
  else
    say "making the format from $BUNDLE_DIR"
    rm -f "$FORMAT"
    fmt_path=$(realpath -m "$FORMAT")
    make -C "$ENGINE" "$fmt_path" FORMAT="$fmt_path" BUNDLE="$(realpath "$BUNDLE_DIR")"
    format_key > "$FORMAT_STAMP"
  fi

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

DONE=
for command; do
  case $command in
    setup|bundle|format|app|check|release) $command ;;
    *) usage ;;
  esac
done
