-- The formation sketcher (V1's pieces) was retired; dance.<domain> is now the Move the Butte page.
DROP TABLE pieces;

-- What each signed-in person picked: which pieces they're in, which shared to-dos they've done,
-- and their own to-dos. One small JSON document per person.
CREATE TABLE people (
    email       TEXT        PRIMARY KEY,
    body        JSONB       NOT NULL,
    updated_at  TIMESTAMPTZ NOT NULL DEFAULT now()
);
