-- 0012_create_workflows.sql
-- Durable replayable workflow executions, step logs, non-seq patch markers, and signals.

CREATE TABLE workflow_execution (
  id BIGSERIAL PRIMARY KEY,
  workflow_name TEXT NOT NULL,
  workflow_version INTEGER NOT NULL CHECK (workflow_version >= 1),
  idempotency_key TEXT NOT NULL,
  status TEXT NOT NULL CHECK (status IN (
    'Pending','Running','WaitingTimer','WaitingSignal',
    'Compensating','CompensationFailed','Cancelled',
    'Completed','Failed','DeterminismFailed'
  )),
  input_json JSONB NOT NULL,
  output_json JSONB NULL,
  error_json JSONB NULL,
  lease_owner TEXT NULL,
  lease_expires_at TIMESTAMPTZ NULL,
  fencing_token BIGINT NOT NULL DEFAULT 0,
  wake_seq BIGINT NOT NULL DEFAULT 0,
  correlation_id TEXT NULL,
  trace_id TEXT NULL,
  wake_at TIMESTAMPTZ NULL,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  updated_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  UNIQUE (workflow_name, idempotency_key)
);

CREATE INDEX workflow_execution_status_wake_idx
  ON workflow_execution (status, wake_at);

CREATE TABLE workflow_step_log (
  workflow_id BIGINT NOT NULL REFERENCES workflow_execution(id) ON DELETE CASCADE,
  step_seq INTEGER NOT NULL CHECK (step_seq >= 1),
  step_key TEXT NOT NULL,
  schema_version INTEGER NOT NULL CHECK (schema_version >= 1),
  kind TEXT NOT NULL CHECK (kind IN ('StepTx','Activity','Primitive','CompensationReg')),
  status TEXT NOT NULL CHECK (status IN ('Completed','Compensated','Failed')),
  output_json JSONB NOT NULL,
  completed_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  PRIMARY KEY (workflow_id, step_seq)
);

CREATE TABLE workflow_patch_marker (
  workflow_id BIGINT NOT NULL REFERENCES workflow_execution(id) ON DELETE CASCADE,
  patch_id TEXT NOT NULL,
  recorded_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  PRIMARY KEY (workflow_id, patch_id)
);

CREATE TABLE workflow_signal (
  id BIGSERIAL PRIMARY KEY,
  workflow_id BIGINT NOT NULL REFERENCES workflow_execution(id) ON DELETE CASCADE,
  signal_name TEXT NOT NULL,
  idempotency_key TEXT NOT NULL,
  payload_json JSONB NOT NULL,
  consumed_at TIMESTAMPTZ NULL,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  UNIQUE (workflow_id, idempotency_key)
);

CREATE INDEX workflow_signal_unread_idx
  ON workflow_signal (workflow_id, signal_name, id)
  WHERE consumed_at IS NULL;
