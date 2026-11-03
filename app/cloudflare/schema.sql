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
