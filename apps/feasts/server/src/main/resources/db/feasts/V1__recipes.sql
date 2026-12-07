-- Family recipes. Ingredients and steps are JSON, the same nested shape the original Firestore
-- app stored, since they are always read and written with their recipe.
CREATE TABLE recipes (
    id          TEXT        PRIMARY KEY,
    title       TEXT        NOT NULL,
    servings    INT,
    ingredients JSONB       NOT NULL DEFAULT '[]',
    steps       JSONB       NOT NULL DEFAULT '[]',
    notes       TEXT,
    source_url  TEXT,
    tags        TEXT[]      NOT NULL DEFAULT '{}',
    created_by  TEXT        NOT NULL,
    updated_by  TEXT        NOT NULL,
    created_at  TIMESTAMPTZ NOT NULL DEFAULT now(),
    updated_at  TIMESTAMPTZ NOT NULL DEFAULT now()
);
CREATE INDEX recipes_created_at ON recipes (created_at DESC);
