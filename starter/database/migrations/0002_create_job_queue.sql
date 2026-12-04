CREATE TABLE job_queue (
  id BIGSERIAL PRIMARY KEY,
  queue_name TEXT NOT NULL DEFAULT 'default',
  job_type TEXT NOT NULL DEFAULT 'envelope',
  payload_version INTEGER NOT NULL DEFAULT 1 CHECK (payload_version >= 1),
  payload JSONB NOT NULL,
  idempotency_key TEXT NULL,
  status TEXT NOT NULL DEFAULT 'queued'
    CHECK (status IN ('queued', 'retry', 'locked', 'completed', 'failed')),
  attempts INTEGER NOT NULL DEFAULT 0 CHECK (attempts >= 0),
  max_attempts INTEGER NOT NULL DEFAULT 5 CHECK (max_attempts >= 1),
  run_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  locked_at TIMESTAMPTZ NULL,
  locked_by TEXT NULL,
  lease_expires_at TIMESTAMPTZ NULL,
  last_error JSONB NULL,
  completed_at TIMESTAMPTZ NULL,
  failed_at TIMESTAMPTZ NULL,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  updated_at TIMESTAMPTZ NOT NULL DEFAULT now()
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

CREATE OR REPLACE FUNCTION sync_job_queue_envelope_metadata()
RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
  IF NEW.job_type = 'envelope' AND (NEW.payload ? 'jobType') THEN
    NEW.job_type := NEW.payload->>'jobType';
  END IF;
  IF (NEW.payload ? 'payloadVersion') THEN
    NEW.payload_version := (NEW.payload->>'payloadVersion')::integer;
  END IF;
  IF NEW.idempotency_key IS NULL AND (NEW.payload ? 'idempotencyKey') THEN
    NEW.idempotency_key := NEW.payload->>'idempotencyKey';
  END IF;
  RETURN NEW;
END;
$$;

CREATE TRIGGER trg_job_queue_sync_envelope
  BEFORE INSERT ON job_queue
  FOR EACH ROW EXECUTE FUNCTION sync_job_queue_envelope_metadata();
