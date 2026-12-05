-- Square 2.1: Accounts authentication fields, server-backed sessions, single-use auth tokens, and login throttling.

ALTER TABLE account_record ADD COLUMN password_hash TEXT NOT NULL DEFAULT '';
ALTER TABLE account_record ADD COLUMN email_verified_at TIMESTAMP NULL;
ALTER TABLE account_record ADD COLUMN updated_at TIMESTAMP NOT NULL DEFAULT '1970-01-01T00:00:00Z';
UPDATE account_record SET updated_at = created_at WHERE updated_at = '1970-01-01T00:00:00Z';

CREATE TABLE auth_session (
  session_hash TEXT PRIMARY KEY,
  account_id INTEGER NULL REFERENCES account_record(id) ON DELETE CASCADE,
  csrf_token TEXT NOT NULL,
  flash_json TEXT NOT NULL DEFAULT '{}' CHECK (json_valid(flash_json)),
  ip_address TEXT NULL,
  user_agent TEXT NULL,
  last_activity_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  expires_at TIMESTAMP NOT NULL,
  revoked_at TIMESTAMP NULL,
  created_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);

CREATE INDEX idx_auth_session_account_active
  ON auth_session (account_id)
  WHERE account_id IS NOT NULL AND revoked_at IS NULL;

CREATE INDEX idx_auth_session_expires_at
  ON auth_session (expires_at);

CREATE TABLE auth_token (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  account_id INTEGER NOT NULL REFERENCES account_record(id) ON DELETE CASCADE,
  purpose TEXT NOT NULL CHECK (purpose IN ('email_verification', 'password_reset')),
  token_hash TEXT NOT NULL UNIQUE,
  expires_at TIMESTAMP NOT NULL,
  consumed_at TIMESTAMP NULL,
  created_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);

CREATE INDEX idx_auth_token_account_purpose
  ON auth_token (account_id, purpose, created_at DESC);

CREATE INDEX idx_auth_token_expires_at
  ON auth_token (expires_at);

CREATE TABLE login_attempt (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  throttle_key TEXT NOT NULL,
  attempted_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  succeeded BOOLEAN NOT NULL DEFAULT 0
);

CREATE INDEX idx_login_attempt_key_time
  ON login_attempt (throttle_key, attempted_at DESC);

CREATE INDEX idx_login_attempt_attempted_at
  ON login_attempt (attempted_at);
