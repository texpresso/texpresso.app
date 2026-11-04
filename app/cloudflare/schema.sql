-- The tables of the app in its D1 database (DB in deploy.sh), made by
-- deploy.sh app: each statement must be safe to run again.

-- Messages of the feedback form (feedback.js). uid: a random id kept by the
-- browser that sent it, to find (or delete) the messages of one browser.
CREATE TABLE IF NOT EXISTS feedback (
  id         INTEGER PRIMARY KEY AUTOINCREMENT,
  uid        TEXT    NOT NULL,
  created_at TEXT    NOT NULL,
  name       TEXT,
  email      TEXT,
  message    TEXT    NOT NULL,
  version    TEXT,
  bundle     TEXT,
  country    TEXT
);
CREATE INDEX IF NOT EXISTS idx_feedback_uid ON feedback (uid, created_at);
CREATE INDEX IF NOT EXISTS idx_feedback_created ON feedback (created_at);

-- Crash reports (crashes.js): one row per crash (signature: its kind,
-- message and first frame) and browser (uid), count adding its repeats.
CREATE TABLE IF NOT EXISTS crashes (
  id         INTEGER PRIMARY KEY AUTOINCREMENT,
  uid        TEXT    NOT NULL,
  signature  TEXT    NOT NULL,
  first_at   TEXT    NOT NULL,
  last_at    TEXT    NOT NULL,
  count      INTEGER NOT NULL,
  kind       TEXT    NOT NULL,
  message    TEXT    NOT NULL,
  stack      TEXT,
  version    TEXT,
  bundle     TEXT,
  backend    TEXT,
  agent      TEXT,
  country    TEXT
);
CREATE INDEX IF NOT EXISTS idx_crashes_uid ON crashes (uid, signature, last_at);
CREATE INDEX IF NOT EXISTS idx_crashes_signature ON crashes (signature, last_at);

-- The mailbox (mailbox.js, deploy/MAILBOX.md): rooms of shared projects
-- whose changes are kept, and their entries, encrypted by the browsers.
-- token: SHA-256 (hex) of the room's token. Times in seconds since 1970,
-- created_at in milliseconds (it tells a room from one made again).
-- day, writes: the writes of the room on that day (days since 1970).
-- deploy/mailboxd.py makes the same tables.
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
-- An entry in parts of at most 1 MiB (D1 limits rows to 2 MB)
CREATE TABLE IF NOT EXISTS mailbox_log (
  room TEXT    NOT NULL,
  seq  INTEGER NOT NULL,
  part INTEGER NOT NULL,
  data BLOB    NOT NULL,
  PRIMARY KEY (room, seq, part)
);
