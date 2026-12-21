-- The family's shopping lists. One household: no family ids. Ids for things made on a phone
-- (lists, items, parts, trips) are the phone's own, so a replayed write finds its row and stops.
-- Nothing a person can undo is hard-deleted: a removed item has deleted_at, a bought one bought_trip.

CREATE TABLE lists (
    id         TEXT        PRIMARY KEY,
    name       TEXT        NOT NULL,
    kind       TEXT        NOT NULL DEFAULT 'custom' CHECK (kind IN ('groceries', 'custom')),
    archived   BOOLEAN     NOT NULL DEFAULT false,
    created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);
-- The fixed Groceries list (Feasts adds to it); it can't be renamed, archived or deleted.
INSERT INTO lists (id, name, kind) VALUES ('groceries', 'Groceries', 'groceries');

CREATE TABLE items (
    id          TEXT        PRIMARY KEY,
    list_id     TEXT        NOT NULL REFERENCES lists (id),
    name        TEXT        NOT NULL,
    key         TEXT        NOT NULL,  -- the normalized name, for merging and memory
    section     TEXT        NOT NULL,
    note        TEXT        NOT NULL DEFAULT '',
    added_by    TEXT        NOT NULL,
    checked     BOOLEAN     NOT NULL DEFAULT false,
    checked_by  TEXT,
    checked_at  TIMESTAMPTZ,
    created_at  TIMESTAMPTZ NOT NULL DEFAULT now(),
    deleted_at  TIMESTAMPTZ,
    bought_trip TEXT
);
CREATE INDEX items_on_list ON items (list_id) WHERE deleted_at IS NULL AND bought_trip IS NULL;

-- Each amount as it was added (by hand or from a recipe); totals are worked out when shown.
CREATE TABLE parts (
    id           TEXT             PRIMARY KEY,
    item_id      TEXT             NOT NULL REFERENCES items (id),
    source       TEXT             NOT NULL CHECK (source IN ('manual', 'recipe')),
    added_by     TEXT,
    recipe_id    TEXT,
    recipe_title TEXT,
    amount       DOUBLE PRECISION,
    unit         TEXT,
    added_at     TIMESTAMPTZ      NOT NULL DEFAULT now()
);
CREATE INDEX parts_item ON parts (item_id);
CREATE INDEX parts_recipe ON parts (recipe_id) WHERE recipe_id IS NOT NULL;

CREATE TABLE stores (
    name       TEXT        PRIMARY KEY,
    created_by TEXT        NOT NULL,
    created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);
CREATE UNIQUE INDEX stores_name_lower ON stores (lower(name));

CREATE TABLE trips (
    id         TEXT        PRIMARY KEY,
    list_id    TEXT        NOT NULL REFERENCES lists (id),
    store      TEXT,
    started_by TEXT        NOT NULL,
    started_at TIMESTAMPTZ NOT NULL DEFAULT now(),
    done_at    TIMESTAMPTZ
);
CREATE UNIQUE INDEX trips_one_open ON trips (list_id) WHERE done_at IS NULL;

-- The order things were checked off on a trip, for learning each store's section order.
CREATE TABLE check_events (
    trip_id  TEXT NOT NULL REFERENCES trips (id),
    seq      INT  NOT NULL,
    item_key TEXT NOT NULL,
    section  TEXT NOT NULL,
    PRIMARY KEY (trip_id, seq)
);

CREATE TABLE history (
    id           BIGSERIAL   PRIMARY KEY,
    trip_id      TEXT        NOT NULL REFERENCES trips (id),
    list_id      TEXT        NOT NULL REFERENCES lists (id),
    item_id      TEXT        NOT NULL REFERENCES items (id),
    key          TEXT        NOT NULL,
    display_name TEXT        NOT NULL,
    section      TEXT        NOT NULL,
    store        TEXT,
    bought_at    TIMESTAMPTZ NOT NULL DEFAULT now()
);
CREATE INDEX history_key ON history (key);
CREATE INDEX history_trip ON history (trip_id);

-- A section someone picked for an item name wins over the keyword guess from then on.
CREATE TABLE section_overrides (
    key        TEXT        PRIMARY KEY,
    section    TEXT        NOT NULL,
    updated_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

-- Milestone 6: an aisle locked for an item at a store, and each store's learned section order.
CREATE TABLE aisle_locks (
    store TEXT NOT NULL,
    key   TEXT NOT NULL,
    aisle INT  NOT NULL,
    PRIMARY KEY (store, key)
);

CREATE TABLE store_orders (
    store    TEXT             NOT NULL,
    section  TEXT             NOT NULL,
    avg_rank DOUBLE PRECISION NOT NULL,
    samples  INT              NOT NULL,
    PRIMARY KEY (store, section)
);
