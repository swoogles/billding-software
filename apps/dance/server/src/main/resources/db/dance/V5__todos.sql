-- The leaders' to-dos, for one piece or everyone, posted on the page (they were a list in Butte).
-- Each dancer's ticks stay in their own Prefs document (`done`). Removing one hides it, for Undo.
CREATE TABLE todos (
    id          TEXT        PRIMARY KEY,
    text        TEXT        NOT NULL,
    piece       TEXT,
    added_by    TEXT        NOT NULL,
    created_at  TIMESTAMPTZ NOT NULL DEFAULT now(),
    updated_at  TIMESTAMPTZ NOT NULL DEFAULT now(),
    removed_at  TIMESTAMPTZ
);
