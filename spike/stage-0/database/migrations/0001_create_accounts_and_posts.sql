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
