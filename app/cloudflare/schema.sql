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
  country    TEXT,
  -- treated (deploy/db.sh treat): NULL while open, else done, later,
  -- wontfix... since status_at, with a note. (Columns added later: also in
  -- deploy/db.sh, which adds them to the tables made before them.)
  status     TEXT,
  status_at  TEXT,
  note       TEXT
);
CREATE INDEX IF NOT EXISTS idx_feedback_uid ON feedback (uid, created_at);
CREATE INDEX IF NOT EXISTS idx_feedback_created ON feedback (created_at);

-- Our answers to the feedback (deploy/db.sh reply), read by the browser
-- that sent it (its uid: GET feedback?uid=, feedback.js) when the app
-- opens, then twice a day. feedback_id: the message answered.
CREATE TABLE IF NOT EXISTS replies (
  id          INTEGER PRIMARY KEY AUTOINCREMENT,
  uid         TEXT    NOT NULL,
  created_at  TEXT    NOT NULL,
  message     TEXT    NOT NULL,
  feedback_id INTEGER
);
CREATE INDEX IF NOT EXISTS idx_replies_uid ON replies (uid, created_at);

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
