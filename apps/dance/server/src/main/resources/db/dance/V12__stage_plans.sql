-- Each piece's formations, uploaded by one of its leaders from dance-formations
-- (piece.flat.numbered.json), so the app can draw the stage in step with videos and the song.
CREATE TABLE stage_plans (
    piece       TEXT        PRIMARY KEY,
    body        JSONB       NOT NULL,
    updated_by  TEXT        NOT NULL,
    updated_at  TIMESTAMPTZ NOT NULL DEFAULT now()
);
