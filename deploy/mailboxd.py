#!/usr/bin/env python3
"""The mailbox of shared projects on a server of its own (MAILBOX.md):
the API of app/cloudflare/mailbox.js, in an SQLite database with the same
tables. Python's standard library only.

Usage:
    python3 mailboxd.py --db mailbox.db [--port 8787] [--origin https://example.com]
    python3 mailboxd.py --db mailbox.db --import mailbox.sql
                                (rooms exported by mailbox-migrate.sh)

It serves BASE = http://HOST:PORT/mailbox/ (--prefix), in plain HTTP: put
it behind a proxy for HTTPS (Caddy: `reverse_proxy localhost:8787`), and
give config.js of the app (MAILBOX_URL of deploy.sh) its public address.
--origin: the origin of the app (CORS), repeatable.

app/server.py uses Mailbox locally (build/mailbox.db).
"""

import argparse
import hashlib
import json
import os
import re
import sqlite3
import struct
import sys
import threading
import time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from urllib.parse import urlsplit, parse_qs

SIZE = 20 * 1024 * 1024   # bytes of a room
TTL = 7 * 24 * 3600       # seconds kept after the last write
WRITES = 2000             # writes of a room a day
PART = 1024 * 1024        # bytes of a row of mailbox_log (as in D1)
GC = 5                    # expired rooms deleted at each write

ROOM = re.compile(r'^([A-Za-z0-9_-]{8,64})(/log|/snapshot)?$')
TOKEN = re.compile(r'^Bearer ([A-Za-z0-9_-]{16,128})$')

# As app/cloudflare/schema.sql
SCHEMA = """
CREATE TABLE IF NOT EXISTS mailbox_rooms (
  room       TEXT    PRIMARY KEY,
  token      TEXT    NOT NULL,
  created_at INTEGER NOT NULL,
  expires_at INTEGER NOT NULL,
  last       INTEGER NOT NULL DEFAULT 0,
  snapshot   INTEGER NOT NULL DEFAULT 0,
  entries    INTEGER NOT NULL DEFAULT 0,
  size       INTEGER NOT NULL DEFAULT 0,
  day        INTEGER NOT NULL DEFAULT 0,
  writes     INTEGER NOT NULL DEFAULT 0
);
CREATE INDEX IF NOT EXISTS idx_mailbox_expires ON mailbox_rooms (expires_at);
CREATE TABLE IF NOT EXISTS mailbox_log (
  room TEXT    NOT NULL,
  seq  INTEGER NOT NULL,
  part INTEGER NOT NULL,
  data BLOB    NOT NULL,
  PRIMARY KEY (room, seq, part)
);
"""


def iso(t):
    return time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime(t))


def iso_ms(ms):
    return time.strftime('%Y-%m-%dT%H:%M:%S', time.gmtime(ms // 1000)) + '.%03dZ' % (ms % 1000)


class Error(Exception):
    def __init__(self, status, message):
        super().__init__(message)
        self.status = status


class Mailbox:
    """handle(method, path under BASE, query, headers, body)
    → (status, headers, body)"""

    def __init__(self, path, readonly=False):
        self.db = sqlite3.connect(path, isolation_level=None, check_same_thread=False)
        self.db.row_factory = sqlite3.Row
        self.db.executescript(SCHEMA)
        self.lock = threading.Lock()
        self.readonly = readonly

    def import_sql(self, path):
        with open(path, encoding='utf-8') as f:
            sql = f.read()
        with self.lock:
            self.db.executescript('BEGIN;\n' + sql + '\nCOMMIT;')
        n = self.db.execute('SELECT COUNT(*) FROM mailbox_rooms').fetchone()[0]
        return n

    def handle(self, method, path, query, headers, body):
        try:
            with self.lock:
                self.db.execute('BEGIN IMMEDIATE')
                try:
                    reply = self.request(method, path, query, headers, body)
                    self.db.execute('COMMIT')
                except BaseException:
                    self.db.execute('ROLLBACK')
                    raise
            return reply
        except Error as e:
            return self.json({'ok': False, 'error': str(e)}, e.status)

    @staticmethod
    def json(value, status=200, headers=None):
        return status, {'Content-Type': 'application/json; charset=utf-8', 'Cache-Control': 'no-store',
                        **(headers or {})}, json.dumps(value).encode()

    def state(self, r, status=200, **extra):
        return self.json({'ok': True, **extra, 'created': iso_ms(r['created_at']), 'last': r['last'], 'snapshot': r['snapshot'],
                          'entries': r['entries'], 'size': r['size'], 'expires': iso(r['expires_at']),
                          'limits': {'size': SIZE, 'ttl': TTL}}, status)

    def room(self, room):
        return self.db.execute('SELECT * FROM mailbox_rooms WHERE room = ?', (room,)).fetchone()

    def collect(self, t):
        expired = [r[0] for r in self.db.execute(
            'SELECT room FROM mailbox_rooms WHERE expires_at < ? ORDER BY expires_at LIMIT ?', (t, GC))]
        for room in expired:
            self.forget(room)

    def forget(self, room):
        self.db.execute('DELETE FROM mailbox_log WHERE room = ?', (room,))
        self.db.execute('DELETE FROM mailbox_rooms WHERE room = ?', (room,))

    def put_entry(self, room, seq, data):
        for part, at in enumerate(range(0, max(len(data), 1), PART)):
            self.db.execute('INSERT INTO mailbox_log (room, seq, part, data) VALUES (?, ?, ?, ?)',
                            (room, seq, part, data[at:at + PART]))

    def request(self, method, path, query, headers, body):
        m = ROOM.match(path)
        if not m:
            raise Error(404, 'No such address.')
        room, sub = m.group(1), m.group(2) or ''
        write = method != 'GET'
        if write and self.readonly:
            raise Error(503, 'The mailbox is moving: try again later.')
        token = TOKEN.match(headers.get('Authorization') or '')
        if not token:
            raise Error(400, 'No token.')
        digest = hashlib.sha256(token.group(1).encode()).hexdigest()
        t = int(time.time())
        today = t // 86400

        r = self.room(room)
        live = r is not None and r['expires_at'] >= t
        if live and r['token'] != digest:
            raise Error(403, 'This room has another key.')

        if sub == '' and method == 'PUT':
            if live:
                return self.state(r)
            self.collect(t)
            self.forget(room)
            self.db.execute('INSERT INTO mailbox_rooms (room, token, created_at, expires_at, day, writes) '
                            'VALUES (?, ?, ?, ?, ?, 1)', (room, digest, int(time.time() * 1000), t + TTL, today))
            return self.state(self.room(room), 201)
        if not live:
            raise Error(404, 'No such room.')

        if sub == '' and method == 'GET':
            return self.state(r)
        if sub == '' and method == 'DELETE':
            self.forget(room)
            return self.json({'ok': True})

        if sub == '/log' and method == 'GET':
            try:
                after = int(query.get('after', ['0'])[0])
            except ValueError:
                raise Error(400, 'after: not a number.')
            out, seq, chunks = [], None, []
            def flush():
                if seq is not None:
                    data = b''.join(chunks)
                    out.append(struct.pack('>II', seq, len(data)) + data)
            for row in self.db.execute('SELECT seq, data FROM mailbox_log WHERE room = ? AND seq > ? '
                                       'ORDER BY seq, part', (room, after)):
                if row['seq'] != seq:
                    flush()
                    seq, chunks = row['seq'], []
                chunks.append(bytes(row['data']))
            flush()
            return 200, {'Content-Type': 'application/octet-stream', 'Cache-Control': 'no-store',
                         'Mailbox-Last': str(r['last']), 'Mailbox-Expires': iso(r['expires_at'])}, b''.join(out)

        if not write or sub not in ('/log', '/snapshot') or method != ('POST' if sub == '/log' else 'PUT'):
            raise Error(405, 'Not a request of the mailbox.')
        writes = r['writes'] + 1 if r['day'] == today else 1
        if writes > WRITES:
            raise Error(429, 'Too many changes kept today in this room.')
        if len(body) < 13:
            raise Error(400, 'Not an entry.')
        self.collect(t)

        if sub == '/log':
            if r['size'] + len(body) > SIZE:
                raise Error(413, 'This room is full.')
            seq = r['last'] + 1
            self.db.execute('UPDATE mailbox_rooms SET last = ?, entries = entries + 1, size = size + ?, '
                            'expires_at = ?, day = ?, writes = ? WHERE room = ?',
                            (seq, len(body), t + TTL, today, writes, room))
            self.put_entry(room, seq, body)
            return self.state(self.room(room), seq=seq)

        try:
            upto = int(query.get('upto', [''])[0])
        except ValueError:
            raise Error(400, 'upto: not an entry of this room.')
        if not 1 <= upto <= r['last']:
            raise Error(400, 'upto: not an entry of this room.')
        if upto <= r['snapshot']:
            raise Error(409, 'A newer snapshot is there.')
        if len(body) > SIZE:
            raise Error(413, 'This room is full.')
        self.db.execute('DELETE FROM mailbox_log WHERE room = ? AND seq <= ?', (room, upto))
        self.put_entry(room, upto, body)
        self.db.execute('UPDATE mailbox_rooms SET snapshot = MAX(snapshot, ?1), expires_at = ?2, day = ?3, '
                        'writes = ?4, entries = (SELECT COUNT(DISTINCT seq) FROM mailbox_log WHERE room = ?5), '
                        'size = (SELECT COALESCE(SUM(LENGTH(data)), 0) FROM mailbox_log WHERE room = ?5) '
                        'WHERE room = ?5', (upto, t + TTL, today, writes, room))
        return self.state(self.room(room))


def serve(mailbox, prefix, origins, bind, port):
    class Handler(BaseHTTPRequestHandler):
        def cors(self):
            origin = self.headers.get('Origin')
            if origin and (origin in origins or '*' in origins):
                self.send_header('Access-Control-Allow-Origin', origin)
                self.send_header('Vary', 'Origin')
                self.send_header('Access-Control-Expose-Headers', 'Mailbox-Last, Mailbox-Expires')

        def do_OPTIONS(self):
            self.send_response(204)
            self.cors()
            self.send_header('Access-Control-Allow-Methods', 'GET, PUT, POST, DELETE')
            self.send_header('Access-Control-Allow-Headers', 'Authorization, Content-Type')
            self.send_header('Access-Control-Max-Age', '86400')
            self.end_headers()

        def answer(self):
            url = urlsplit(self.path)
            length = int(self.headers.get('Content-Length') or 0)
            if length > SIZE + 1024:
                status, headers, body = Mailbox.json({'ok': False, 'error': 'This room is full.'}, 413)
            elif not url.path.startswith(prefix):
                status, headers, body = Mailbox.json({'ok': False, 'error': 'No such address.'}, 404)
            else:
                body = self.rfile.read(length) if length else b''
                status, headers, body = mailbox.handle(self.command, url.path[len(prefix):],
                                                       parse_qs(url.query), self.headers, body)
            self.send_response(status)
            self.cors()
            for k, v in headers.items():
                self.send_header(k, v)
            self.send_header('Content-Length', str(len(body)))
            self.end_headers()
            self.wfile.write(body)

        do_GET = do_PUT = do_POST = do_DELETE = answer

    server = ThreadingHTTPServer((bind, port), Handler)
    print(f'mailbox on http://{bind}:{port}{prefix}', file=sys.stderr)
    server.serve_forever()


def main():
    parser = argparse.ArgumentParser(description='The mailbox of shared projects (MAILBOX.md).')
    parser.add_argument('--db', required=True, help='the SQLite database (made if needed)')
    parser.add_argument('--import', dest='sql', help='add the rooms of this export (mailbox-migrate.sh), then stop')
    parser.add_argument('-b', '--bind', default='127.0.0.1')
    parser.add_argument('-p', '--port', type=int, default=8787)
    parser.add_argument('--prefix', default='/mailbox/', help='the path of BASE (default /mailbox/)')
    parser.add_argument('--origin', action='append', default=[], help="the app's origin, for CORS (repeatable)")
    parser.add_argument('--readonly', action='store_true', help='refuse writes (503), while moving')
    args = parser.parse_args()
    mailbox = Mailbox(args.db, args.readonly)
    if args.sql:
        print(f'{mailbox.import_sql(args.sql)} rooms in {args.db}', file=sys.stderr)
        return
    serve(mailbox, '/' + args.prefix.strip('/') + '/', args.origin, args.bind, args.port)


if __name__ == '__main__':
    main()
