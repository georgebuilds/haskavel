-- Square 3.2: Distributed scheduler runs, shared JSON cache, and shared HTTP/API rate-limit buckets.

CREATE TABLE scheduled_task_run (
  id BIGSERIAL PRIMARY KEY,
  task_name TEXT NOT NULL CHECK (length(btrim(task_name)) >= 1 AND length(task_name) <= 160),
  scheduled_for TIMESTAMPTZ NOT NULL,
  status TEXT NOT NULL CHECK (
    status IN ('running', 'running_concurrent', 'succeeded', 'failed', 'skipped_overlap', 'timed_out')
  ),
  worker_node TEXT NOT NULL CHECK (length(btrim(worker_node)) >= 1),
  correlation_id TEXT NOT NULL CHECK (length(btrim(correlation_id)) >= 1),
  started_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  lease_expires_at TIMESTAMPTZ NOT NULL,
  finished_at TIMESTAMPTZ NULL,
  duration_ms BIGINT NULL CHECK (duration_ms IS NULL OR duration_ms >= 0),
  error_message TEXT NULL,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

-- Enforces at most one active SkipIfRunning execution per task_name at the database layer.
CREATE UNIQUE INDEX idx_scheduled_task_run_active
  ON scheduled_task_run (task_name)
  WHERE status = 'running';

-- Guarantees every (task_name, scheduled_for) minute tick executes at most once across replicas.
CREATE UNIQUE INDEX idx_scheduled_task_run_tick
  ON scheduled_task_run (task_name, scheduled_for);

-- Accelerates expired-lease scans on each scheduler tick for crashed-node takeover.
CREATE INDEX idx_scheduled_task_run_running_lease
  ON scheduled_task_run (lease_expires_at ASC)
  WHERE status IN ('running', 'running_concurrent');

-- Supports recent run inspection and historical pruning per task.
CREATE INDEX idx_scheduled_task_run_started_at
  ON scheduled_task_run (task_name, started_at DESC);

CREATE TABLE app_cache_entry (
  cache_key TEXT PRIMARY KEY CHECK (length(cache_key) >= 1 AND length(cache_key) <= 250),
  payload JSONB NOT NULL,
  expires_at TIMESTAMPTZ NOT NULL,
  updated_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE INDEX idx_app_cache_entry_expires_at
  ON app_cache_entry (expires_at);

CREATE TABLE rate_limit_bucket (
  bucket_key TEXT PRIMARY KEY CHECK (length(bucket_key) >= 1 AND length(bucket_key) <= 250),
  window_start TIMESTAMPTZ NOT NULL,
  hit_count INTEGER NOT NULL CHECK (hit_count >= 0),
  expires_at TIMESTAMPTZ NOT NULL,
  updated_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE INDEX idx_rate_limit_bucket_expires_at
  ON rate_limit_bucket (expires_at);
