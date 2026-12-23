-- Two servers run this app over one database: this one and the Blood version. So who holds a
-- discussion's stick is kept here rather than in either's memory. Both use the database's clock,
-- and a row whose time has passed counts as gone.
CREATE TABLE sticks (
    discussion_id UUID PRIMARY KEY REFERENCES discussions(id),
    holder UUID NOT NULL REFERENCES participants(id),
    recording BOOLEAN NOT NULL,
    since TIMESTAMPTZ NOT NULL,
    expires_at TIMESTAMPTZ NOT NULL
);

CREATE TABLE cooldowns (
    discussion_id UUID NOT NULL REFERENCES discussions(id),
    participant_id UUID NOT NULL REFERENCES participants(id),
    until TIMESTAMPTZ NOT NULL,
    PRIMARY KEY (discussion_id, participant_id)
);

-- 'waiting' for this server to clean it up (whichever version it was sent to), 'ready' once there's
-- an MP3 and it's in the episode, or 'raw' when it couldn't be cleaned up, so only the recording stands.
ALTER TABLE segments ADD COLUMN state TEXT NOT NULL DEFAULT 'ready' CHECK (state IN ('waiting', 'ready', 'raw'));
CREATE INDEX idx_segments_waiting ON segments(created_at) WHERE state = 'waiting';
COMMENT ON COLUMN segments.storage_key IS 'Where it is in the bucket under discuss/, and before December 2026 also under DD_AUDIO_DIR';
