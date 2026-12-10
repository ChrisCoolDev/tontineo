-- Migration: create_rounds_table

-- +ask Up
CREATE TABLE IF NOT EXISTS rounds (
  id BIGSERIAL PRIMARY KEY,
  group_id BIGINT NOT NULL REFERENCES groups(id) ON DELETE CASCADE,
  round_number INTEGER NOT NULL CHECK (round_number > 0),
  beneficiary_user_id BIGINT REFERENCES users(id) ON DELETE SET NULL,
  due_date TEXT NOT NULL,
  status TEXT NOT NULL DEFAULT 'UPCOMING' CHECK (status IN ('UPCOMING', 'OPEN', 'COMPLETED')),
  payout_confirmed_at TIMESTAMPTZ,
  created_at TIMESTAMPTZ NOT NULL DEFAULT NOW(),
  UNIQUE (group_id, round_number)
);

CREATE INDEX IF NOT EXISTS idx_rounds_group_status ON rounds (group_id, status, round_number ASC);
CREATE INDEX IF NOT EXISTS idx_rounds_due_date ON rounds (status, due_date ASC);

-- +ask Down
DROP TABLE IF EXISTS rounds;
