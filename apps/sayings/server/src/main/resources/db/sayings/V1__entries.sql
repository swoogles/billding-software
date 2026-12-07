-- Things Morgan has said, written down by her parents. One entry per thing, with when it was
-- written down and by whom; photos hang off entries and live on disk (SAYINGS_DIR/photos).
CREATE TABLE entries (
    id           UUID PRIMARY KEY,
    text         TEXT        NOT NULL,
    author_email TEXT        NOT NULL,
    author_name  TEXT        NOT NULL,
    created_at   TIMESTAMPTZ NOT NULL DEFAULT now(),
    -- Where an imported entry came from (e.g. its email), so an import can run again safely.
    source       TEXT UNIQUE
);
CREATE INDEX entries_created_at ON entries (created_at DESC);

CREATE TABLE photos (
    id           UUID PRIMARY KEY,
    entry_id     UUID        NOT NULL REFERENCES entries(id) ON DELETE CASCADE,
    content_type TEXT        NOT NULL,
    created_at   TIMESTAMPTZ NOT NULL DEFAULT now()
);
CREATE INDEX photos_entry ON photos (entry_id);
