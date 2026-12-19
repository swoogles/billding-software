-- Each piece's formations as its leaders make them in the app, one per section of the song
-- (Blocking: the stage, the teams, and a formation per cue id). Saved a section at a time.
CREATE TABLE stage_blocking (
    piece       TEXT        PRIMARY KEY,
    body        JSONB       NOT NULL,
    updated_by  TEXT        NOT NULL,
    updated_at  TIMESTAMPTZ NOT NULL DEFAULT now()
);
