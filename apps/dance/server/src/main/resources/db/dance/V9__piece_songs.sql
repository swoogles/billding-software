-- Each piece's rehearsal song, uploaded by one of its leaders and served only to people signed in
-- to the dance app (the app keeps it in its own storage on the phone). `version` is a hash of the
-- bytes, so phones fetch it again only when a leader uploads a new cut.
CREATE TABLE piece_songs (
    piece        TEXT        PRIMARY KEY,
    name         TEXT        NOT NULL,
    content_type TEXT        NOT NULL,
    version      TEXT        NOT NULL,
    size         INTEGER     NOT NULL,
    bytes        BYTEA       NOT NULL,
    uploaded_by  TEXT        NOT NULL,
    uploaded_at  TIMESTAMPTZ NOT NULL DEFAULT now()
);
