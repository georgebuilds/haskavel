-- Baseline schema snapshot after 0001_create_accounts_and_posts.sql and
-- 0002_create_job_queue.sql, used by probe M-10 (prior-schema-snapshot upgrade).
--
-- The DDL below is the verbatim content of both migrations. The history table uses
-- the Stage 0 shape, which does not have the origin column, so the upgrade also proves
-- that the runner adds origin inside the advisory lock before reading history.
-- Execute this file with search_path pinned to an empty target schema; it does not
-- qualify object names.

-- ---------------------------------------------------------------------------
-- 0001_create_accounts_and_posts.sql
-- ---------------------------------------------------------------------------
CREATE TABLE account_record (
  id BIGSERIAL PRIMARY KEY,
  email TEXT NOT NULL UNIQUE,
  display_name TEXT NOT NULL,
  role_tag TEXT NOT NULL DEFAULT 'author',
  created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE TABLE post_record (
  id BIGSERIAL PRIMARY KEY,
  author_id BIGINT NOT NULL REFERENCES account_record(id) ON DELETE RESTRICT,
  title TEXT NOT NULL,
  body TEXT NOT NULL,
  status_tag TEXT NOT NULL CHECK (status_tag IN ('Draft', 'Scheduled', 'Published')),
  scheduled_for TIMESTAMPTZ NULL,
  published_at TIMESTAMPTZ NULL,
  reviewer_id BIGINT NULL REFERENCES account_record(id) ON DELETE SET NULL,
  embargo_date DATE NULL,
  word_budget BIGINT NOT NULL DEFAULT 1000,
  updated_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

-- ---------------------------------------------------------------------------
-- 0002_create_job_queue.sql
-- ---------------------------------------------------------------------------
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

-- ---------------------------------------------------------------------------
-- Stage 0 history table (without origin) and verified SHA-256 digests
-- ---------------------------------------------------------------------------
CREATE TABLE schema_migrations (
  version TEXT PRIMARY KEY,
  filename TEXT NOT NULL,
  checksum_sha256 TEXT NOT NULL CHECK (checksum_sha256 ~ '^[0-9a-f]{64}$'),
  transactional BOOLEAN NOT NULL,
  state TEXT NOT NULL CHECK (state IN ('applied', 'failed_dirty')),
  applied_at TIMESTAMPTZ,
  execution_ms BIGINT
);

INSERT INTO schema_migrations (version, filename, checksum_sha256, transactional, state, applied_at, execution_ms) VALUES
  ('0001', '0001_create_accounts_and_posts.sql', '524bb1e2a525eaa482718d6c4c12d80709f6de276f98c5045e0dd3e78be618e6', true, 'applied', '2026-11-20T09:00:00Z', 12),
  ('0002', '0002_create_job_queue.sql', 'f359cf451c6a8ba47094d31287299f9398cc7bb6c1e2b24da6898a5b6b169560', true, 'applied', '2026-11-20T09:00:01Z', 9);

-- ---------------------------------------------------------------------------
-- Seeded production-like rows that the upgrade must preserve
-- ---------------------------------------------------------------------------
INSERT INTO account_record (id, email, display_name, role_tag, created_at) VALUES
  (1, 'snapshot-author@example.test', 'Snapshot Author', 'editor', '2026-11-20T09:05:00Z');

INSERT INTO post_record (id, author_id, title, body, status_tag, scheduled_for, published_at, reviewer_id, embargo_date, word_budget, updated_at) VALUES
  (1, 1, 'Snapshot post', 'Body written before 0003 and 0004.', 'Published', NULL, '2026-11-20T10:00:00Z', 1, NULL, 1500, '2026-11-20T10:00:00Z');

ALTER SEQUENCE account_record_id_seq RESTART WITH 2;
ALTER SEQUENCE post_record_id_seq RESTART WITH 2;
