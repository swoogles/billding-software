-- Where a video's stage is in its picture, so everyone's spots can be drawn on it: the stage's four corners (back left,
-- back right, front right, front left) as fractions across and down the picture, tapped once by a piece's leader.
-- Only the Blood version reads and writes it.
CREATE TABLE video_lineups (
  video_id TEXT PRIMARY KEY REFERENCES videos(id),
  corners JSONB NOT NULL,
  updated_by TEXT NOT NULL,
  updated_at TIMESTAMPTZ NOT NULL DEFAULT now()
);
