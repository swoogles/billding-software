-- Dance pieces sketched at dance.<domain>: the whole piece (stage, teams, formations) as the JSON
-- the dance-formations tools read. Everyone granted the app sees and edits every piece; version
-- goes up by one on each save, so two people editing at once can't silently overwrite each other.
CREATE TABLE pieces (
    id          UUID PRIMARY KEY,
    title       TEXT        NOT NULL,
    body        JSONB       NOT NULL,
    version     INTEGER     NOT NULL DEFAULT 1,
    created_by  TEXT        NOT NULL,
    created_at  TIMESTAMPTZ NOT NULL DEFAULT now(),
    updated_by  TEXT        NOT NULL,
    updated_at  TIMESTAMPTZ NOT NULL DEFAULT now(),
    deleted_at  TIMESTAMPTZ
);
CREATE INDEX pieces_updated ON pieces (updated_at DESC) WHERE deleted_at IS NULL;
