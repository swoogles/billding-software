-- Videos are uploaded recordings now, kept in the bucket (ObjectStore), not YouTube links: the
-- original, and the 720p copy with the clean song (`file_key`) that dancers download. Old YouTube
-- rows stay, unlisted (no original_key).
ALTER TABLE videos
    ADD COLUMN original_key TEXT,
    ADD COLUMN file_key     TEXT,
    ADD COLUMN poster_key   TEXT,
    ADD COLUMN size         BIGINT NOT NULL DEFAULT 0,
    ADD COLUMN song_offset  DOUBLE PRECISION,
    ADD COLUMN state        TEXT NOT NULL DEFAULT 'ready',
    ADD COLUMN note         TEXT NOT NULL DEFAULT '';
ALTER TABLE videos ALTER COLUMN youtube SET DEFAULT '';
