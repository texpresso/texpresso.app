# HOST=cloudflare (the default) for deploy.sh, which sources it: the site
# and the app as Workers serving static assets (their _headers and
# _redirects), with what runs on the server in the Worker (signalling and
# the mailbox of shared projects, the feedback form and the crash reports
# in a D1 database, the site's functions); the data in an R2 bucket with a
# custom domain, through rclone.
#
# Its settings (see deploy.sh): BUCKET, RCLONE_REMOTE, WORKER_NAME,
# SITE_WORKER_NAME, ZONE, ZONE_ID, DATABASE_NAME, DATABASE_ID, WRANGLER.

host_settings() {
  : "${BUCKET:?BUCKET is not set}"
  RCLONE_REMOTE=${RCLONE_REMOTE:-r2}
  REMOTE=$RCLONE_REMOTE:$BUCKET
  WORKER_NAME=${WORKER_NAME:-texpresso}
  [ -z "$SPLIT" ] || SITE_WORKER_NAME=${SITE_WORKER_NAME:-$WORKER_NAME-site}
  WRANGLER=${WRANGLER:-npx --yes wrangler@4}
  ZONE_ID=${ZONE_ID:-}
  ZONE=${ZONE:-$(printf '%s\n' "${APP_HOST%:*}" | awk -F. '{ print (NF > 1 ? $(NF-1) "." : "") $NF }')}
  DATABASE_NAME=${DATABASE_NAME:-}
  DATABASE_ID=${DATABASE_ID:-}
  if [ -n "$DATABASE_NAME$DATABASE_ID" ] && { [ -z "$DATABASE_NAME" ] || [ -z "$DATABASE_ID" ]; }; then
    die "set both DATABASE_NAME and DATABASE_ID, or neither"
  fi
  # What the Worker serves (worker.js): the feedback form and the crash
  # reports with the database
  HOST_SIGNALING=signal/ HOST_MAILBOX=mailbox/ HOST_FEEDBACK= HOST_CRASHES=
  [ -z "$DATABASE_ID" ] || HOST_FEEDBACK=feedback HOST_CRASHES=crash
}

host_describe() {
  cat <<EOF
  BUCKET          $BUCKET (rclone: $REMOTE)
  DATABASE_NAME   ${DATABASE_NAME:-(none: no feedback form)}${DATABASE_ID:+ ($DATABASE_ID)}
  WORKER_NAME     $WORKER_NAME (zone $ZONE)
  ZONE_ID         ${ZONE_ID:-(not set)}
  WRANGLER        $WRANGLER
EOF
}

host_preflight() {
  set -- $WRANGLER
  command -v "$1" > /dev/null 2>&1 || bad "$1 not found (WRANGLER=$WRANGLER)"
  if who=$($WRANGLER whoami 2>&1) && ! printf '%s\n' "$who" | grep -qi 'not authenticated'; then
    echo "  ok   wrangler: $(printf '%s\n' "$who" | grep -oiE '[^ ]+@[^ ]+|account[^|]*' | head -1)"
  else
    bad "wrangler is not logged in: $WRANGLER login"
  fi
  if [ -n "$DATABASE_NAME" ]; then
    $WRANGLER d1 info "$DATABASE_NAME" > /dev/null 2>&1 && echo "  ok   database $DATABASE_NAME" ||
      bad "database $DATABASE_NAME not found: $WRANGLER d1 create $DATABASE_NAME"
  fi
}

# What release says of the hosts
host_notes() {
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
}

host_setup() {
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

# The site's Worker, on a host of its own (in SITE_OUT, next to assets/)
host_build_site() {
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
}

# The site's Worker deployed, with the tables of its database
host_publish_site() {
  if [ -n "$DATABASE_ID" ] && [ -f "$SITE/schema.sql" ]; then
    say "database $DATABASE_NAME: the tables of the site"
    (cd "$SITE_OUT" && $WRANGLER d1 execute "$DATABASE_NAME" --remote --yes --file "$SITE/schema.sql")
  fi
  say "deploying $SITE_WORKER_NAME: the site on $SITE_ORIGIN/${MOVED_PATH:+, the page of the former address on /$MOVED_PATH/}"
  (cd "$SITE_OUT" && $WRANGLER deploy)
}

# The app's Worker (in OUT/app, next to assets/)
host_build_app() {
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
}

# The app's Worker deployed (with the site, on its host or its own), and
# the tables of the database
host_publish_app() {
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
}

# Whether DATA_URL caches FILE (cf-cache-status): right after it is
# filled, the cache may not answer yet, a few tries
host_cached() {
  for i in 1 2 3 4 5; do
    c=$(get -H 'Accept-Encoding: br' "$1" | header cf-cache-status)
    [ "$c" != HIT ] || break
    sleep 1
  done
  [ "$c" = HIT ] && ok "bundle files are cached" || ko "$1: cf-cache-status '${c:-none}' on 5 more requests: add the cache rule"
}
