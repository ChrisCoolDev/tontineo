-- Migration: create_groups_table

-- +ask Up
CREATE TABLE IF NOT EXISTS groups (
  id BIGSERIAL PRIMARY KEY,
  owner_id BIGINT NOT NULL REFERENCES users(id) ON DELETE RESTRICT,
  name TEXT NOT NULL,
  description TEXT NOT NULL DEFAULT '',
  mode TEXT NOT NULL CHECK (mode IN ('ROTATING', 'GOAL')),
  contribution_cents BIGINT NOT NULL CHECK (contribution_cents > 0),
  goal_amount_cents BIGINT CHECK (goal_amount_cents IS NULL OR goal_amount_cents > 0),
  currency TEXT NOT NULL DEFAULT 'EUR',
  frequency TEXT NOT NULL CHECK (frequency IN ('WEEKLY', 'BIWEEKLY', 'MONTHLY')),
  grace_period_hours INTEGER NOT NULL DEFAULT 48 CHECK (grace_period_hours >= 0),
  status TEXT NOT NULL DEFAULT 'DRAFT' CHECK (status IN ('DRAFT', 'ACTIVE', 'COMPLETED')),
  invite_code TEXT NOT NULL UNIQUE,
  created_at TIMESTAMPTZ NOT NULL DEFAULT NOW()
);

CREATE INDEX IF NOT EXISTS idx_groups_status ON groups (status, id DESC);

-- +ask Down
DROP TABLE IF EXISTS groups;
