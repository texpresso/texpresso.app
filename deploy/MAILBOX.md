# The mailbox: changes kept for those who come back

A shared project (app/ui/collab.js) goes from browser to browser while
they are online together. When the others have left, someone can ask to
**keep the changes**: every browser of the project then also stores its
changes in a *mailbox*, encrypted, and those who come back read them
there. It is an opt-in, without guarantee: a room is forgotten some days
after its last change, and its writes may be refused (full, too many, the
server down). The copy of each browser stays the reference.

The server stores blobs it cannot read: the key is in the link of the
share, which never reaches it. Anyone can run one: this file is the
API, implemented by

- `app/cloudflare/mailbox.js`: the Worker of a deployment, in its D1
  database (`app/cloudflare/schema.sql`), at `APP_URL/mailbox/`;
- `deploy/mailboxd.py`: a server of its own (Python, SQLite), for a VPS;
  `app/server.py` uses it locally.

Both use the same tables: `deploy/mailbox-migrate.sh` moves the rooms of
a deployment to a server of its own.

## In the app

- **The offer.** When the last other person of a shared project leaves,
  the app offers to keep the changes (and in the Share dialog, at any
  time). Accepting creates the room on the server, and stores the whole
  project there: someone opening the link later gets it from there,
  nobody else online.
- **Storing.** While others are online, they have the changes: nothing is
  stored. The browser left alone stores what the room lacks, its own
  changes and those of the others it received, as one entry: after a
  minute without changes, and when the tab is hidden or closes. Hidden or
  closing, a browser stores even with others online (they may all be
  leaving at once): two browsers storing the same changes is harmless.
  Opening the project, alone, a browser first stores what the room does
  not have yet (changes made offline, or not stored before the tab
  closed).
- **Reading.** When the project opens, when the tab comes back, then every
  5 minutes, the browser reads the entries it has not seen. Changes of
  others, read there, are announced, and underlined with the name of
  their author.
- **Compacting.** When a room has more than 40 entries since its last
  snapshot, a browser that has read them all replaces them with one
  snapshot of the whole project.
- **Stopping.** Anyone of the project can stop keeping it: the room is
  deleted at once, for everyone. A browser that stops sharing leaves the
  room as it is, for the others.

## Keys

The link of a share is `#join=ROOM.KEY`: `ROOM` names the room (8 to 64
characters `A-Za-z0-9_-`), `KEY` is 16 random bytes (base64url). From
`KEY`, HKDF-SHA256 (empty salt) derives:

| info | bytes | use |
|---|---|---|
| `texpresso mailbox token` | 32 | the token of the room (base64url), sent to the server |
| `texpresso mailbox key` | 32 | AES-256-GCM key of the entries |

The server keeps the SHA-256 of the token (hex) given when the room was
made, and refuses the requests with another one: who has the link can
read, write and delete; the server, which never sees `KEY`, can check
the token but not decrypt.

An **entry**, as stored: a random 12-byte IV, then the AES-GCM
ciphertext of a version byte and a body:

    body:  u32 big-endian n, n bytes of JSON header, Yjs update (v1)
    1      the body as is
    2      the body compressed (deflate-raw, RFC 1951)

Writers compress when it makes the body smaller (TeX sources of a paper
3 to 4 times, a short file 2 times; small changes and pictures or PDFs,
compressed already, are stored as is), before encrypting:
encrypted bytes do not compress. The server sees the size of the
compressed entries, as it saw that of the others: it learns nothing more
that matters, since only those with the link can write.

The header is `{ "user": { "name", "color" }, "authors": { ID: { "name",
"color" }… } }`: who stored the entry, and the users of the Yjs clients
of its update known to that browser (for authorship: an entry holds the
changes of several people). Readers ignore fields they do not know.

## API

`BASE` is the address of the mailbox, ending with `/` (`mailbox` of
`config.js`). Every request has `Authorization: Bearer TOKEN`. Bodies of
entries are `application/octet-stream`; other answers are JSON. Errors are
`{ "ok": false, "error": "a sentence" }`, with:

| status | meaning | the app |
|---|---|---|
| 400 | malformed request | — |
| 403 | another token | the room is not this one's |
| 404 | no such room (never made, deleted, or expired) | not kept |
| 409 | snapshot older than the last | reads again |
| 413 | over the room's size | stops storing, says so |
| 429 | too many writes today | tries again later |
| 503 | not now (moving, read-only) | tries again later |

**State** of a room, in the answers below:

    { "ok": true, "created": "2026-11-04T09:30:00.123Z", "last": 57, "snapshot": 12, "entries": 46, "size": 182345,
      "expires": "2026-11-11T09:30:00Z",
      "limits": { "size": 20971520, "ttl": 604800 } }

`created`: when the room was made, to the millisecond: a room deleted then
made again under the same name is another room, whose numbers start
again, and a browser seeing another `created` forgets what it read of the
former; `last`: the sequence number of the last entry (0: none); `snapshot`: that
of the last snapshot (0: none); `entries`: entries stored, a snapshot
counting as one; `size`: their bytes; `expires`: when the room will be
forgotten, `ttl` seconds after its last write; `limits.size`: the bytes
it may hold.

| request | does |
|---|---|
| `PUT BASE/ROOM` | makes the room (201), or nothing if it exists with this token (200) → state |
| `GET BASE/ROOM` | → state |
| `DELETE BASE/ROOM` | deletes the room and its entries → `{ "ok": true }` |
| `POST BASE/ROOM/log` + entry | appends it → state, with `seq`, its number |
| `GET BASE/ROOM/log?after=N` | the entries numbered more than N, in order |
| `PUT BASE/ROOM/snapshot?upto=N` + entry | replaces the entries numbered N or less with this one, numbered N → state |

`GET …/log` answers `application/octet-stream`: for each entry, its number
(u32 big-endian), its length (u32 big-endian), its bytes. The headers
`Mailbox-Last` and `Mailbox-Expires` give `last` and `expires`.

A snapshot replaces what the entries it covers did, so that it must hold
all of them: the browser makes it from a project in which it has read the
entries up to N. `upto` must be at most `last`; at most `snapshot`, 409.
Applying an entry twice, or a snapshot after the entries it covers,
changes nothing (Yjs): retries and concurrent snapshots are harmless.

Writes (making a room, appending, snapshots) set `expires` again. Reads do
not.

**CORS.** A server on another origin than the app's answers the
preflights (`OPTIONS`) of the app's origin, allowing the methods `GET`,
`PUT`, `POST`, `DELETE` and the header `Authorization`, and exposes
`Mailbox-Last` and `Mailbox-Expires`. HTTPS: the app's page cannot call
`http:` addresses.

## Limits of the servers here

| | |
|---|---|
| size of a room | 20 MiB |
| kept | 7 days after the last write |
| writes of a room | 2,000 a day |

Expired rooms are deleted as other rooms are written.

## Moving to a server of its own

From the D1 database of a deployment (CONF of `deploy.sh`) to
`deploy/mailboxd.py` on a VPS:

1. In CONF, `MAILBOX_READONLY=1`, then `deploy.sh CONF app`: the Worker
   refuses writes with 503 and the browsers keep them for later.
2. `deploy/mailbox-migrate.sh CONF mailbox.sql`: exports the rooms and
   their entries.
3. On the VPS: `python3 mailboxd.py --db mailbox.db --import mailbox.sql`,
   then run it (`--help`) behind an HTTPS proxy, with `--origin` the
   app's origin.
4. In CONF, `MAILBOX_URL=https://vps.example.com/mailbox/`, without
   `MAILBOX_READONLY`, then `deploy.sh CONF app`.

Tabs opened before step 4 store into the former mailbox, refused: they
store into the new one once reloaded, from what their project has.
