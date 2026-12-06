-- 0010_create_notifications.sql
-- Transactional multi-channel notification inbox with explicit payload versioning.

CREATE TABLE notification_record (
  id BIGSERIAL PRIMARY KEY,
  notification_version INTEGER NOT NULL DEFAULT 1 CHECK (notification_version >= 1),
  recipient_id BIGINT NOT NULL REFERENCES account_record(id) ON DELETE CASCADE,
  notification_type TEXT NOT NULL,
  payload_json JSONB NOT NULL,
  read_at TIMESTAMPTZ NULL,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE INDEX idx_notification_record_recipient_created
  ON notification_record (recipient_id, created_at DESC, id DESC);

CREATE INDEX idx_notification_record_recipient_unread
  ON notification_record (recipient_id, read_at)
  WHERE read_at IS NULL;

CREATE INDEX idx_notification_record_read_at
  ON notification_record (read_at)
  WHERE read_at IS NOT NULL;
