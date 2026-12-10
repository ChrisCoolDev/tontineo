-- Migration: create_users_table

-- +ask Up
CREATE TABLE IF NOT EXISTS users (
  id BIGSERIAL PRIMARY KEY,
  email TEXT NOT NULL UNIQUE,
  password_hash TEXT NOT NULL,
  full_name TEXT NOT NULL,
  avatar_url TEXT NOT NULL DEFAULT '',
  payout_details TEXT NOT NULL DEFAULT '',
  trust_score INTEGER NOT NULL DEFAULT 100 CHECK (trust_score >= 0 AND trust_score <= 100),
  created_at TIMESTAMPTZ NOT NULL DEFAULT NOW()
);

-- +ask Down
DROP TABLE IF EXISTS users;
