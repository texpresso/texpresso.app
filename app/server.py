#!/usr/bin/env python3
"""
Simple HTTP server with address reuse.

Features:
- Serves files from multiple root directories (searched in the order provided);
  PREFIX=DIR serves DIR under /PREFIX/ (e.g. the app under /beta/, as deployed).
- Sets socket option SO_REUSEADDR so the server can restart quickly after a crash or stop.
- Works on both IPv4 and IPv6 (where supported).

Usage:
    python3 server.py [PREFIX=]DIR ...      (Makefile: the site at /, the app at /beta/)

Optional arguments:
    -b, --bind   Interface to bind to (default: 127.0.0.1)
    -p, --port   Port number (default: 8000)
"""

import sys
import os
import argparse
from http.server import HTTPServer, ThreadingHTTPServer, SimpleHTTPRequestHandler
from urllib.parse import unquote, urlsplit, parse_qs
import socket
import json
import time

# The messages of the feedback form, as the deployed app saves them in D1
# (cloudflare/feedback.js): one JSON object per line
FEEDBACK = os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'build', 'feedback.jsonl')
# Our answers to it (GET .../feedback?uid=, as deploy/db.sh reply writes them
# in D1): one JSON object per line, { uid, created_at, message }, written by hand
REPLIES = os.path.join(os.path.dirname(FEEDBACK), 'feedback-replies.jsonl')
# The crash reports (cloudflare/crashes.js), likewise, without throttling
CRASHES = os.path.join(os.path.dirname(FEEDBACK), 'crashes.jsonl')
# The mailbox of shared projects (deploy/MAILBOX.md): deploy/mailboxd.py, in
# build/mailbox.db, at .../mailbox/
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'deploy'))
from mailboxd import Mailbox
MAILBOX = None


class ReuseAddrHTTPServer(ThreadingHTTPServer):
    """HTTPServer with SO_REUSEADDR enabled."""
    allow_reuse_address = True

    def server_bind(self):
        # Enable address reuse before binding
        self.socket.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        super().server_bind()


class MultiRootHTTPRequestHandler(SimpleHTTPRequestHandler):
    """Handler that searches multiple roots for a file."""

    # Filled by the server startup code
    roots = []

    def translate_path(self, path):
        """Map request URL to a filesystem path, searching through all roots
        (prefix, directory) whose prefix the path is under."""
        path = unquote(urlsplit(path).path)
        for prefix, root in self.roots:
            if prefix and path != prefix and not path.startswith(prefix + '/'):
                continue
            # Normalise and prevent directory traversal
            rel = os.path.normpath(path[len(prefix):]).lstrip("/\\")
            if rel.startswith(".."):
                continue
            candidate = os.path.join(root, '' if rel == '.' else rel)
            if os.path.commonpath([os.path.abspath(candidate), root]) != root:
                continue
            if os.path.isdir(candidate):
                index = os.path.join(candidate, "index.html")
                if os.path.isfile(index):
                    # A folder: its address ends with /, as the deployment does
                    return index if path.endswith('/') else candidate
            if os.path.isfile(candidate):
                return candidate
        return ""

    #def send_head(self):
    #    """Same as base but injects security headers."""
    #    file_path = self.translate_path(self.path)
    #    print(f"path: {self.path}, translated to: {file_path}")
    #    if not file_path:
    #        self.send_error(404, "File not found")
    #        return None

    #    # Temporarily replace self.path so the parent method works correctly
    #    original_path = self.path
    #    self.path = file_path
    #    try:
    #        result = super().send_head()
    #    finally:
    #        self.path = original_path

    #    return result

    def log_message(self, format, *args):
        sys.stderr.write("%s - - [%s] %s\n" % (
            self.client_address[0],
            self.log_date_time_string(),
            format % args))

    # .../mailbox/REST: the mailbox, under any prefix
    def mailbox(self):
        global MAILBOX
        url = urlsplit(self.path)
        head, sep, rest = url.path.partition('/mailbox/')
        if not sep:
            return False
        if MAILBOX is None:
            os.makedirs(os.path.dirname(FEEDBACK), exist_ok=True)
            MAILBOX = Mailbox(os.path.join(os.path.dirname(FEEDBACK), 'mailbox.db'))
        length = int(self.headers.get('Content-Length') or 0)
        body = self.rfile.read(length) if length else b''
        status, headers, data = MAILBOX.handle(self.command, rest, parse_qs(url.query), self.headers, body)
        self.send_response(status)
        for k, v in headers.items():
            self.send_header(k, v)
        self.send_header('Content-Length', str(len(data)))
        self.end_headers()
        self.wfile.write(data)
        return True

    def do_GET(self):
        if self.mailbox():
            return
        url = urlsplit(self.path)
        if url.path.endswith('/feedback'):
            uid = parse_qs(url.query).get('uid', [''])[0]
            replies = []
            if os.path.exists(REPLIES):
                with open(REPLIES, encoding='utf-8') as f:
                    for i, line in enumerate(f):
                        r = json.loads(line) if line.strip() else None
                        if r and r.get('uid') == uid:
                            replies.append({'id': i + 1, 'at': r['created_at'], 'message': r['message']})
            data = json.dumps({'ok': True, 'replies': replies}).encode()
            self.send_response(200)
            self.send_header('Content-Type', 'application/json; charset=utf-8')
            self.send_header('Cache-Control', 'no-store')
            self.send_header('Content-Length', str(len(data)))
            self.end_headers()
            self.wfile.write(data)
            return
        super().do_GET()

    def do_PUT(self):
        if not self.mailbox():
            self.send_error(405)

    def do_DELETE(self):
        if not self.mailbox():
            self.send_error(405)

    def do_POST(self):
        if self.mailbox():
            return
        path = urlsplit(self.path).path
        if not path.endswith(('/feedback', '/crash')):
            self.send_error(404, "Not found")
            return
        try:
            body = json.loads(self.rfile.read(int(self.headers.get('Content-Length', 0))) or b'null')
        except ValueError:
            body = None
        if path.endswith('/crash'):
            if not isinstance(body, dict) or not body.get('kind') or not body.get('message'):
                reply = 400, {'ok': False, 'error': 'Not a crash report.'}
            else:
                os.makedirs(os.path.dirname(CRASHES), exist_ok=True)
                with open(CRASHES, 'a', encoding='utf-8') as f:
                    f.write(json.dumps({'created_at': time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime()), **body}) + '\n')
                reply = 200, {'ok': True}
        elif not isinstance(body, dict):
            reply = 400, {'ok': False, 'error': 'The message could not be read.'}
        elif not any(str(body.get(k) or '').strip() for k in ('message', 'name', 'email')):
            reply = 400, {'ok': False, 'error': 'Write a message first.'}
        else:
            os.makedirs(os.path.dirname(FEEDBACK), exist_ok=True)
            with open(FEEDBACK, 'a', encoding='utf-8') as f:
                f.write(json.dumps({'created_at': time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime()), **body}) + '\n')
            reply = 200, {'ok': True}
        data = json.dumps(reply[1]).encode()
        self.send_response(reply[0])
        self.send_header('Content-Type', 'application/json; charset=utf-8')
        self.send_header('Content-Length', str(len(data)))
        self.end_headers()
        self.wfile.write(data)

    # --csp: the Content-Security-Policy of the app (deploy/csp.py), from
    # the pages of the first root that has index.html, computed again for
    # each response (the pages may change); on its pages only, as deployed
    # (csp.py: the workers have the policies of their own responses)
    csp = None
    csp_app = None
    # (--isolated: a cross-origin isolated page, SharedArrayBuffer: the
    # engine in a thread without JSPI, ocaml/src/ffi/web/engine_thread.ml)
    isolated = False

    def end_headers(self):
        # (any origin may read: the webview of the VS Code extension, vscode/,
        # loads the app's scripts and data from here)
        self.send_header("Access-Control-Allow-Origin", "*")
        if self.isolated:
            self.send_header("Cross-Origin-Opener-Policy", "same-origin")
            self.send_header("Cross-Origin-Embedder-Policy", "require-corp")
            self.send_header("Cross-Origin-Resource-Policy", "cross-origin")
        page = urlsplit(self.path).path
        if self.csp and self.csp_app and (page.endswith('/') or page.endswith('.html')):
            name = 'Content-Security-Policy' + ('-Report-Only' if self.csp == 'report-only' else '')
            self.send_header(name, csp_policy(self.csp_app))
        super().end_headers()

def parse_args():
    parser = argparse.ArgumentParser(
        description="Simple HTTP server with address reuse."
    )
    parser.add_argument(
        "roots",
        nargs="+",
        help="Root directories to serve files from (searched in order), as DIR or PREFIX=DIR (under /PREFIX/)."
    )
    parser.add_argument("-b", "--bind", default="127.0.0.1",
                        help="Interface to bind to (default: 127.0.0.1).")
    parser.add_argument("-p", "--port", type=int, default=8000,
                        help="Port number (default: 8000).")
    parser.add_argument("--csp", choices=["report-only", "enforce"],
                        help="Send the app's Content-Security-Policy (deploy/csp.py).")
    parser.add_argument("--isolated", action="store_true",
                        help="Send COOP/COEP: a cross-origin isolated page (SharedArrayBuffer).")
    return parser.parse_args()


def main():
    args = parse_args()

    # Resolve and validate roots
    absolute_roots = []
    for r in args.roots:
        prefix, _, d = r.rpartition('=')
        abs_r = os.path.abspath(d)
        if not os.path.isdir(abs_r):
            sys.exit(f"Error: root directory does not exist or is not a directory: {d}")
        absolute_roots.append(('/' + prefix.strip('/') if prefix.strip('/') else '', abs_r))

    MultiRootHTTPRequestHandler.roots = absolute_roots
    MultiRootHTTPRequestHandler.isolated = args.isolated
    if args.csp:
        global csp_policy
        sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'deploy'))
        from csp import policy as csp_policy
        MultiRootHTTPRequestHandler.csp = args.csp
        MultiRootHTTPRequestHandler.csp_app = next(
            (r for _, r in absolute_roots if os.path.isfile(os.path.join(r, 'index.html'))), None)

    server_address = (args.bind, args.port)
    httpd = ReuseAddrHTTPServer(server_address, MultiRootHTTPRequestHandler)

    print(f"Serving HTTP on {args.bind} port {args.port} (http://{args.bind}:{args.port}/) ...")
    print("Root directories (searched in order):")
    for i, (prefix, r) in enumerate(absolute_roots, 1):
        print(f"  {i}. {prefix or ''}/ -> {r}")

    try:
        httpd.serve_forever()
    except KeyboardInterrupt:
        print("\nServer stopped by user.")
    finally:
        httpd.server_close()


if __name__ == "__main__":
    main()
