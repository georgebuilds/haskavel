CREATE TABLE account_record (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  email TEXT NOT NULL UNIQUE,
  display_name TEXT NOT NULL,
  role_tag TEXT NOT NULL DEFAULT 'author',
  created_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);

CREATE TABLE post_record (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  author_id INTEGER NOT NULL REFERENCES account_record(id) ON DELETE RESTRICT,
  title TEXT NOT NULL,
  body TEXT NOT NULL,
  status_tag TEXT NOT NULL CHECK (status_tag IN ('Draft', 'Scheduled', 'Published')),
  scheduled_for TIMESTAMP NULL,
  published_at TIMESTAMP NULL,
  reviewer_id INTEGER NULL REFERENCES account_record(id) ON DELETE SET NULL,
  embargo_date DATE NULL,
  word_budget INTEGER NOT NULL DEFAULT 1000,
  updated_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);
