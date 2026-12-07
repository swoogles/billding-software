-- DistributedDiscussion, in its own schema of the shared database. People sign in through the
-- host (auth.<domain>), so a participant is simply a verified email.

CREATE TABLE participants (
    id UUID PRIMARY KEY,
    email TEXT NOT NULL UNIQUE,
    display_name TEXT,
    created_at TIMESTAMPTZ NOT NULL DEFAULT NOW()
);

-- Discussions (episodes-to-be)
CREATE TABLE discussions (
    id UUID PRIMARY KEY,
    topic TEXT NOT NULL,
    creator_id UUID NOT NULL REFERENCES participants(id),
    target_duration_seconds INT NOT NULL DEFAULT 600,
    status TEXT NOT NULL DEFAULT 'open',  -- scheduled, open, locked, closed, published
    scheduled_start TIMESTAMPTZ,
    is_locked BOOLEAN NOT NULL DEFAULT FALSE,
    created_at TIMESTAMPTZ NOT NULL DEFAULT NOW(),
    closed_at TIMESTAMPTZ
);

CREATE TABLE discussion_participants (
    discussion_id UUID NOT NULL REFERENCES discussions(id),
    participant_id UUID NOT NULL REFERENCES participants(id),
    joined_at TIMESTAMPTZ NOT NULL DEFAULT NOW(),
    PRIMARY KEY (discussion_id, participant_id)
);

CREATE TABLE segments (
    id UUID PRIMARY KEY,
    discussion_id UUID NOT NULL REFERENCES discussions(id),
    participant_id UUID NOT NULL REFERENCES participants(id),
    duration_seconds DOUBLE PRECISION NOT NULL,
    storage_key TEXT NOT NULL,  -- path under DD_AUDIO_DIR
    created_at TIMESTAMPTZ NOT NULL DEFAULT NOW()
);

-- Participation stats (for the fairness algorithm)
CREATE TABLE participation_stats (
    participant_id UUID NOT NULL REFERENCES participants(id),
    discussion_id UUID NOT NULL REFERENCES discussions(id),
    segment_count INT NOT NULL DEFAULT 0,
    total_duration_seconds DOUBLE PRECISION NOT NULL DEFAULT 0,
    last_contribution_at TIMESTAMPTZ,
    PRIMARY KEY (participant_id, discussion_id)
);

-- Invite links: anyone who opens one and signs in joins the discussion. Reusable, so one link
-- can go to a group chat; they stop working once the discussion is closed.
CREATE TABLE invite_links (
    id UUID PRIMARY KEY,
    discussion_id UUID NOT NULL REFERENCES discussions(id),
    created_by UUID NOT NULL REFERENCES participants(id),
    token TEXT NOT NULL UNIQUE,
    created_at TIMESTAMPTZ NOT NULL DEFAULT NOW()
);

CREATE INDEX idx_segments_discussion ON segments(discussion_id);
CREATE INDEX idx_segments_participant ON segments(participant_id);
CREATE INDEX idx_discussions_status ON discussions(status);
CREATE INDEX idx_invite_links_discussion ON invite_links(discussion_id);
