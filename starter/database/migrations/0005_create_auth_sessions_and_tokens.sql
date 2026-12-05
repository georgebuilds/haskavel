-- Square 2.1: Accounts authentication fields, server-backed sessions, single-use auth tokens, and login throttling.

ALTER TABLE account_record
  ADD COLUMN password_hash TEXT NOT NULL DEFAULT '',
  ADD COLUMN email_verified_at TIMESTAMPTZ NULL,
  ADD COLUMN updated_at TIMESTAMPTZ NOT NULL DEFAULT now();

CREATE TABLE auth_session (
  session_hash TEXT PRIMARY KEY,
  account_id BIGINT NULL REFERENCES account_record(id) ON DELETE CASCADE,
  csrf_token TEXT NOT NULL,
  flash_json JSONB NOT NULL DEFAULT '{}'::jsonb,
  ip_address TEXT NULL,
  user_agent TEXT NULL,
  last_activity_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  expires_at TIMESTAMPTZ NOT NULL,
  revoked_at TIMESTAMPTZ NULL,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE INDEX idx_auth_session_account_active
  ON auth_session (account_id)
  WHERE account_id IS NOT NULL AND revoked_at IS NULL;

CREATE INDEX idx_auth_session_expires_at
  ON auth_session (expires_at);

CREATE TABLE auth_token (
  id BIGSERIAL PRIMARY KEY,
  account_id BIGINT NOT NULL REFERENCES account_record(id) ON DELETE CASCADE,
  purpose TEXT NOT NULL CHECK (purpose IN ('email_verification', 'password_reset')),
  token_hash TEXT NOT NULL UNIQUE,
  expires_at TIMESTAMPTZ NOT NULL,
  consumed_at TIMESTAMPTZ NULL,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE INDEX idx_auth_token_account_purpose
  ON auth_token (account_id, purpose, created_at DESC);

CREATE INDEX idx_auth_token_expires_at
  ON auth_token (expires_at);

CREATE TABLE login_attempt (
  id BIGSERIAL PRIMARY KEY,
  throttle_key TEXT NOT NULL,
  attempted_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  succeeded BOOLEAN NOT NULL DEFAULT FALSE
);

CREATE INDEX idx_login_attempt_key_time
  ON login_attempt (throttle_key, attempted_at DESC);

CREATE INDEX idx_login_attempt_attempted_at
  ON login_attempt (attempted_at);
