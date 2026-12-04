ALTER TABLE post_record
  ADD COLUMN subtitle TEXT NULL,
  ADD COLUMN editor_id BIGINT NULL REFERENCES account_record(id) ON DELETE SET NULL;
