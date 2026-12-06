ALTER TABLE job_queue
  ADD COLUMN correlation_id TEXT NULL;

ALTER TABLE job_queue
  ADD COLUMN timeout_seconds INTEGER NOT NULL DEFAULT 60 CHECK (timeout_seconds >= 1);

CREATE INDEX idx_job_queue_expired_leases
  ON job_queue (queue_name, lease_expires_at ASC, id ASC)
  WHERE status = 'locked';
