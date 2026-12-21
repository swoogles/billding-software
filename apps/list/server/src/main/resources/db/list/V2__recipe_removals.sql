-- "Remove Lasagna's items" happens at once, with Undo: what it took off is kept here, so Undo puts
-- back exactly those amounts (and the rows that went with them).
CREATE TABLE removals (
    id         TEXT        PRIMARY KEY,
    recipe_id  TEXT        NOT NULL,
    removed_at TIMESTAMPTZ NOT NULL DEFAULT now(),
    undone_at  TIMESTAMPTZ
);

-- The parts as they were (same columns as parts).
CREATE TABLE removed_parts (
    removal_id   TEXT             NOT NULL REFERENCES removals (id),
    id           TEXT             NOT NULL,
    item_id      TEXT             NOT NULL,
    source       TEXT             NOT NULL,
    added_by     TEXT,
    recipe_id    TEXT,
    recipe_title TEXT,
    amount       DOUBLE PRECISION,
    unit         TEXT,
    added_at     TIMESTAMPTZ      NOT NULL,
    PRIMARY KEY (removal_id, id)
);

-- Rows that had nothing left and so went too.
CREATE TABLE removed_items (
    removal_id TEXT NOT NULL REFERENCES removals (id),
    item_id    TEXT NOT NULL,
    PRIMARY KEY (removal_id, item_id)
);
