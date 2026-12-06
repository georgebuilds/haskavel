-- Square 3.2: SQLite 3 companion tables for local scheduler runs, JSON cache, and rate-limit buckets.

CREATE TABLE scheduled_task_run (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  task_name TEXT NOT NULL CHECK (length(trim(task_name)) >= 1 AND length(task_name) <= 160),
  scheduled_for TIMESTAMP NOT NULL,
  status TEXT NOT NULL CHECK (
    status IN ('running', 'running_concurrent', 'succeeded', 'failed', 'skipped_overlap', 'timed_out')
  ),
  worker_node TEXT NOT NULL CHECK (length(trim(worker_node)) >= 1),
  correlation_id TEXT NOT NULL CHECK (length(trim(correlation_id)) >= 1),
  started_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  lease_expires_at TIMESTAMP NOT NULL,
  finished_at TIMESTAMP NULL,
  duration_ms INTEGER NULL CHECK (duration_ms IS NULL OR duration_ms >= 0),
  error_message TEXT NULL,
  created_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);

CREATE UNIQUE INDEX idx_scheduled_task_run_active
  ON scheduled_task_run (task_name)
  WHERE status = 'running';

CREATE UNIQUE INDEX idx_scheduled_task_run_tick
  ON scheduled_task_run (task_name, scheduled_for);

CREATE INDEX idx_scheduled_task_run_running_lease
  ON scheduled_task_run (lease_expires_at ASC)
  WHERE status IN ('running', 'running_concurrent');

CREATE INDEX idx_scheduled_task_run_started_at
  ON scheduled_task_run (task_name, started_at DESC);

CREATE TABLE app_cache_entry (
  cache_key TEXT PRIMARY KEY CHECK (length(cache_key) >= 1 AND length(cache_key) <= 250),
  payload TEXT NOT NULL CHECK (json_valid(payload)),
  expires_at TIMESTAMP NOT NULL,
  updated_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);

CREATE INDEX idx_app_cache_entry_expires_at
  ON app_cache_entry (expires_at);

CREATE TABLE rate_limit_bucket (
  bucket_key TEXT PRIMARY KEY CHECK (length(bucket_key) >= 1 AND length(bucket_key) <= 250),
  window_start TIMESTAMP NOT NULL,
  hit_count INTEGER NOT NULL CHECK (hit_count >= 0),
  expires_at TIMESTAMP NOT NULL,
  updated_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);

CREATE INDEX idx_rate_limit_bucket_expires_at
  ON rate_limit_bucket (expires_at);
