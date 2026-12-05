-- Adds unique URL slugs and optimistic-concurrency version counters to post_record.
-- Runs transactionally inside Laravel.Data.Migrations (no -- migrate:no-transaction header).

ALTER TABLE post_record
  ADD COLUMN slug TEXT NULL,
  ADD COLUMN version BIGINT NOT NULL DEFAULT 1 CHECK (version >= 1);

-- Deterministic backfill for rows created before migration 0006.
UPDATE post_record
  SET slug = 'post-' || id::text
  WHERE slug IS NULL;

ALTER TABLE post_record
  ALTER COLUMN slug SET NOT NULL,
  ADD CONSTRAINT uq_post_record_slug UNIQUE (slug);
