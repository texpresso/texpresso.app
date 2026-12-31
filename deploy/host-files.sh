# HOST=files for deploy.sh, which sources it: directories served by a web
# server of your own. The data in DATA_DEST and the editor in APP_DEST:
# local paths or rclone destinations (sftp:host:/srv/...). The website is
# deployed separately by texpresso.app-ops/site/deploy.sh.
#
# With COMPRESS=br (the default), every data file is stored compressed,
# so that the data host serves all with Content-Encoding: br, one rule.
# deploy.sh writes OUT/Caddyfile, serving the editor and data hosts as the
# editor expects: the headers and redirects of _headers and _redirects
# (left out of the copy), the data host's CORS and encoding
# (deploy/caddyfile.py). Its directories: DATA_ROOT, APP_ROOT, those of
# the server (default: the path of the destination).
#
# Nothing else runs on the server: shared projects, the feedback form and
# the crash reports need servers of their own: SIGNALING_URL, MAILBOX_URL
# (deploy/mailboxd.py), FEEDBACK_URL, CRASHES_URL; without, the editor has
# none.
#
# Its settings (see deploy.sh): DATA_DEST, APP_DEST, DATA_ROOT, APP_ROOT.

# The path of an rclone destination on its server: remote:path, or a path
dest_path() {
  case $1 in
    /*) echo "$1" ;;
    *:*) echo "${1#*:}" ;;
    *) echo "$(pwd)/$1" ;;
  esac
}

host_settings() {
  : "${DATA_DEST:?DATA_DEST is not set: where the data goes (a directory)}"
  : "${APP_DEST:?APP_DEST is not set: where the app goes (a directory)}"
  REMOTE=$DATA_DEST
  DATA_ROOT=${DATA_ROOT:-$(dest_path "$DATA_DEST")}
  APP_ROOT=${APP_ROOT:-$(dest_path "$APP_DEST")}
  data_origin=$(printf '%s\n' "$DATA_URL" | sed -E 's|^(https?://[^/]+).*|\1|')
  [ "$data_origin" = "$DATA_URL" ] || die "DATA_URL $DATA_URL: with HOST=files, the data is at the root of its host"
  [ "$data_origin" != "$ORIGIN" ] ||
    die "DATA_URL $DATA_URL: with HOST=files, the data is on a host of its own"
  HOST_ENCODES_ALL=1
  HOST_SIGNALING= HOST_MAILBOX= HOST_FEEDBACK= HOST_CRASHES=
}

host_describe() {
  echo "  DATA_DEST       $DATA_DEST (served from $DATA_ROOT)"
  echo "  APP_DEST        $APP_DEST (served from $APP_ROOT)"
}

host_preflight() { :; }

host_notes() {
  echo "  Served by your web server: $OUT/Caddyfile, made with the app, says how (deploy/README.md, \"Other hosts\")"
}

host_setup() {
  say "data directory $REMOTE"
  rclone mkdir "$REMOTE"
  rclone lsf "$REMOTE" --max-depth 1 > /dev/null || die "rclone cannot read $REMOTE"
  echo "ok"
}

# The Caddyfile of the editor and data hosts
host_build_app() {
  set -- --data "$DATA_URL" "$DATA_ROOT" "$([ "$STORE" = none ] && echo none || echo br)" \
    --host "$ORIGIN" "$APP_ROOT" "$OUT/app/assets"
  python3 "$DEPLOY/caddyfile.py" "$@" > "$OUT/Caddyfile"
  echo "Caddyfile: $OUT/Caddyfile"
}

host_publish_app() {
  publish_tree "$OUT/app/assets" "$APP_DEST"
  DONE="${DONE}app     $OUT/Caddyfile serves the editor and data hosts
"
}

host_cached() { echo "--   cache not checked (HOST=$HOST)"; }
