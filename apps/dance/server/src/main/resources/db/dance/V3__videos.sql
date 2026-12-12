-- Teaching videos, added on the page by admins and grant holders (they were a list in Butte).
CREATE TABLE videos (
    id            TEXT        PRIMARY KEY,
    piece         TEXT        NOT NULL,
    title         TEXT        NOT NULL,
    youtube       TEXT        NOT NULL,
    start_seconds INT         NOT NULL DEFAULT 0,
    description   TEXT        NOT NULL DEFAULT '',
    added_by      TEXT        NOT NULL,
    created_at    TIMESTAMPTZ NOT NULL DEFAULT now(),
    updated_at    TIMESTAMPTZ NOT NULL DEFAULT now()
);
