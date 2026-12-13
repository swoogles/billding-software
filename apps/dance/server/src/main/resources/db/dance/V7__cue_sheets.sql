-- Each piece's rehearsal cues and beat grid (a CueSheet, as JSON), which the leaders mark and
-- everyone reads. The song itself stays on each dancer's phone; it is never uploaded.
CREATE TABLE cue_sheets (
    piece       TEXT        PRIMARY KEY,
    body        JSONB       NOT NULL,
    updated_by  TEXT        NOT NULL,
    updated_at  TIMESTAMPTZ NOT NULL DEFAULT now()
);
