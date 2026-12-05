CREATE TABLE post_attachment (
  id BIGSERIAL PRIMARY KEY,
  post_id BIGINT NOT NULL REFERENCES post_record(id) ON DELETE CASCADE,
  uploader_id BIGINT NOT NULL REFERENCES account_record(id) ON DELETE RESTRICT,
  object_key TEXT NOT NULL UNIQUE,
  original_filename TEXT NOT NULL,
  content_type TEXT NOT NULL,
  byte_size BIGINT NOT NULL CHECK (byte_size > 0),
  sha256_hex TEXT NOT NULL,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE INDEX idx_post_attachment_post_id
  ON post_attachment (post_id, created_at DESC);
