-- Adds unique URL slugs and optimistic-concurrency version counters to post_record (SQLite 3 companion).
-- SQLite forbids non-constant defaults in ADD COLUMN and forbids ALTER COLUMN SET NOT NULL,
-- so slug uses a temporary empty-string NOT NULL default, backfills deterministically, and
-- enforces uniqueness via CREATE UNIQUE INDEX (detected identically by SchemaCheck).

ALTER TABLE post_record ADD COLUMN slug TEXT NOT NULL DEFAULT '';
ALTER TABLE post_record ADD COLUMN version INTEGER NOT NULL DEFAULT 1 CHECK (version >= 1);

UPDATE post_record SET slug = 'post-' || CAST(id AS TEXT) WHERE slug = '';

CREATE UNIQUE INDEX uq_post_record_slug ON post_record (slug);
