-- 0011_create_oauth_identities.sql (SQLite 3 companion)
-- OAuth2 / OIDC linked account identities and single-use PKCE/state/nonce login attempts.

CREATE TABLE oauth_identity (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  account_id INTEGER NOT NULL REFERENCES account_record(id) ON DELETE CASCADE,
  provider TEXT NOT NULL,
  provider_subject TEXT NOT NULL,
  provider_email TEXT NULL,
  provider_email_verified INTEGER NOT NULL DEFAULT 0 CHECK (provider_email_verified IN (0, 1)),
  created_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  updated_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  UNIQUE (provider, provider_subject)
);

CREATE INDEX idx_oauth_identity_account
  ON oauth_identity (account_id, provider);

CREATE TABLE oauth_login_attempt (
  state_hash TEXT PRIMARY KEY,
  session_hash TEXT NOT NULL,
  provider TEXT NOT NULL,
  code_verifier_ciphertext TEXT NOT NULL,
  nonce_hash TEXT NULL,
  intent TEXT NOT NULL CHECK (intent IN ('login', 'link')),
  account_id INTEGER NULL REFERENCES account_record(id) ON DELETE CASCADE,
  return_to TEXT NULL,
  expires_at TEXT NOT NULL,
  consumed_at TEXT NULL,
  created_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);

CREATE INDEX oauth_login_attempt_expires_idx
  ON oauth_login_attempt (expires_at);
