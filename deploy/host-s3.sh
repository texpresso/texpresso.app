# HOST=s3 for deploy.sh, which sources it: the data in a bucket of any
# S3-compatible storage (AWS S3, Backblaze B2, MinIO, R2...), through
# rclone, each file stored with the headers it is served with
# (Content-Encoding, Cache-Control, Content-Type). The app and the site
# copied by rclone to APP_DEST (and SITE_DEST), e.g. buckets behind a CDN.
#
# Nothing runs on the server: the headers and redirects of the app and
# the site (_headers, _redirects, left out of the copy) are the CDN's to
# apply, and the bucket's CORS rule is set once by hand (setup says how).
# Shared projects, the feedback form and the crash reports need servers
# of their own: SIGNALING_URL, MAILBOX_URL (deploy/mailboxd.py),
# FEEDBACK_URL, CRASHES_URL; without, the app has none.
#
# Its settings (see deploy.sh): BUCKET, RCLONE_REMOTE, APP_DEST, SITE_DEST.

host_settings() {
  : "${BUCKET:?BUCKET is not set}" "${RCLONE_REMOTE:?RCLONE_REMOTE is not set: the rclone remote of the storage}"
  : "${APP_DEST:?APP_DEST is not set: where the app goes (an rclone destination)}"
  [ -z "$SPLIT" ] || : "${SITE_DEST:?SITE_DEST is not set: where the site goes, on a host of its own}"
  REMOTE=$RCLONE_REMOTE:$BUCKET
  HOST_SIGNALING= HOST_MAILBOX= HOST_FEEDBACK= HOST_CRASHES=
}

host_describe() {
  echo "  BUCKET          $BUCKET (rclone: $REMOTE)"
  echo "  APP_DEST        $APP_DEST"
  [ -z "$SPLIT" ] || echo "  SITE_DEST       $SITE_DEST"
}

host_preflight() { :; }

host_notes() {
  echo "  The app${SPLIT:+ and the site} copied by rclone: the headers and redirects of $OUT/app/assets/_headers"
  echo "  and _redirects${SPLIT:+ (and of $SITE_OUT/assets)} are for the CDN to apply (deploy/README.md, \"Other hosts\")"
}

host_setup() {
  say "bucket $REMOTE"
  rclone mkdir "$REMOTE"
  rclone lsf "$REMOTE" --max-depth 1 > /dev/null ||
    die "rclone cannot read $REMOTE: check the remote $RCLONE_REMOTE in ${RCLONE_CONFIG:-the rclone configuration}"
  echo "ok"
  # Any origin may read it (see host-cloudflare.sh)
  printf '%s\n' '{ "CORSRules": [ { "AllowedOrigins": ["*"], "AllowedMethods": ["GET", "HEAD"], "MaxAgeSeconds": 86400 } ] }' > "$OUT/cors.json"
  echo
  echo "Left to do, once: let any origin read the bucket (CORS), e.g. on AWS"
  echo "  aws s3api put-bucket-cors --bucket $BUCKET --cors-configuration file://$OUT/cors.json"
  echo "and serve it at $DATA_URL, keeping the headers stored with the files."
}

host_build_site() { :; }
host_build_app() { :; }

host_publish_site() {
  publish_tree "$SITE_OUT/assets" "$SITE_DEST"
}

host_publish_app() {
  publish_tree "$OUT/app/assets" "$APP_DEST"
  [ -z "$SPLIT" ] || host_publish_site
}

host_cached() { echo "--   cache not checked (HOST=$HOST)"; }
