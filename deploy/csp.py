#!/usr/bin/env python3
# The Content-Security-Policy of the app, from its pages:
#
#   deploy/csp.py APP_DIR      prints the policy (deploy.sh: in _headers)
#   csp.policy(app_dir)        the same (app/server.py, for local testing)
#
# Scripts: the app's own files, its inline scripts by their hashes (the
# theme set before the page shows, the modules of the pages), and wasm. No
# eval, no inline handlers: an injected script does not run, which is what
# protects the API keys of the AI providers people bring. On the pages
# only: a worker has the policy of its own script's response, and the
# engine's worker, which never sees the keys, evaluates the highlight.js
# files of minted (minted.js, synchronously during TeX's run). Connections: any
# https host and the local machine, as the AI endpoint is the user's choice
# (and the bundles, Dropbox and GitHub are https too); so the policy cannot
# keep data in, only scripts out.
import base64, hashlib, os, re, sys

INLINE = re.compile(r'<script(?![^>]*\bsrc=)[^>]*>(.*?)</script>', re.S)


def script_hashes(app_dir):
    hashes = set()
    for name in sorted(os.listdir(app_dir)):
        if not name.endswith('.html'):
            continue
        with open(os.path.join(app_dir, name), encoding='utf-8') as f:
            for body in INLINE.findall(f.read()):
                digest = hashlib.sha256(body.encode('utf-8')).digest()
                hashes.add("'sha256-%s'" % base64.b64encode(digest).decode())
    return sorted(hashes)


def policy(app_dir):
    return '; '.join([
        "default-src 'self'",
        "script-src 'self' 'wasm-unsafe-eval' " + ' '.join(script_hashes(app_dir)),
        # (CodeMirror and the panes set styles from scripts)
        "style-src 'self' 'unsafe-inline'",
        "img-src 'self' data: blob: https:",
        "font-src 'self' data:",
        "connect-src 'self' https: wss: http://localhost:* http://127.0.0.1:*",
        "worker-src 'self' blob:",
        "frame-src 'self' https:",
        "object-src 'none'",
        "base-uri 'self'",
        "form-action 'self'",
    ])


if __name__ == '__main__':
    print(policy(sys.argv[1]))
