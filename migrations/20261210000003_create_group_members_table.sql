-- Migration: create_group_members_table

-- +ask Up
CREATE TABLE IF NOT EXISTS group_members (
  id BIGSERIAL PRIMARY KEY,
  group_id BIGINT NOT NULL REFERENCES groups(id) ON DELETE CASCADE,
  user_id BIGINT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
  role TEXT NOT NULL DEFAULT 'MEMBER' CHECK (role IN ('OWNER', 'TREASURER', 'MEMBER')),
  turn_order INTEGER,
  joined_at TIMESTAMPTZ NOT NULL DEFAULT NOW(),
  UNIQUE (group_id, user_id)
);

CREATE INDEX IF NOT EXISTS idx_group_members_user ON group_members (user_id, group_id);
CREATE INDEX IF NOT EXISTS idx_group_members_group_turn ON group_members (group_id, turn_order ASC, id ASC);

-- +ask Down
DROP TABLE IF EXISTS group_members;
