-- SQLite does not support CONCURRENTLY; index creation runs transactionally.
CREATE INDEX IF NOT EXISTS idx_post_record_published_at
  ON post_record (published_at DESC)
  WHERE status_tag = 'Published';
