CREATE TABLE job_queue (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  queue_name TEXT NOT NULL DEFAULT 'default',
  job_type TEXT NOT NULL DEFAULT 'envelope',
  payload_version INTEGER NOT NULL DEFAULT 1 CHECK (payload_version >= 1),
  payload TEXT NOT NULL CHECK (json_valid(payload)),
  idempotency_key TEXT NULL,
  status TEXT NOT NULL DEFAULT 'queued'
    CHECK (status IN ('queued', 'retry', 'locked', 'completed', 'failed')),
  attempts INTEGER NOT NULL DEFAULT 0 CHECK (attempts >= 0),
  max_attempts INTEGER NOT NULL DEFAULT 5 CHECK (max_attempts >= 1),
  run_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  locked_at TIMESTAMP NULL,
  locked_by TEXT NULL,
  lease_expires_at TIMESTAMP NULL,
  last_error TEXT NULL,
  completed_at TIMESTAMP NULL,
  failed_at TIMESTAMP NULL,
  created_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  updated_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);

CREATE UNIQUE INDEX idx_job_queue_idempotency_key
  ON job_queue (idempotency_key)
  WHERE idempotency_key IS NOT NULL;

CREATE INDEX idx_job_queue_claimable
  ON job_queue (queue_name, run_at ASC, id ASC)
  WHERE status IN ('queued', 'retry', 'locked');

CREATE INDEX idx_job_queue_failed
  ON job_queue (failed_at DESC, id DESC)
  WHERE status = 'failed';

CREATE TRIGGER trg_job_queue_sync_envelope
  AFTER INSERT ON job_queue
  WHEN json_valid(NEW.payload)
BEGIN
  UPDATE job_queue
     SET job_type = CASE
           WHEN NEW.job_type = 'envelope' AND json_extract(NEW.payload, '$.jobType') IS NOT NULL
             THEN CAST(json_extract(NEW.payload, '$.jobType') AS TEXT)
           ELSE NEW.job_type
         END,
         payload_version = CASE
           WHEN json_extract(NEW.payload, '$.payloadVersion') IS NOT NULL
             THEN CAST(json_extract(NEW.payload, '$.payloadVersion') AS INTEGER)
           ELSE NEW.payload_version
         END,
         idempotency_key = CASE
           WHEN NEW.idempotency_key IS NULL AND json_extract(NEW.payload, '$.idempotencyKey') IS NOT NULL
             THEN CAST(json_extract(NEW.payload, '$.idempotencyKey') AS TEXT)
           ELSE NEW.idempotency_key
         END
   WHERE id = NEW.id;
END;
