-- The show's schedule as this version of the app has it, for the Blood version to show. Butte.scala is
-- where it's edited; the server writes it here each time it starts. One row.
CREATE TABLE schedule (
    id         INT PRIMARY KEY DEFAULT 1 CHECK (id = 1),
    body       JSONB NOT NULL,
    updated_at TIMESTAMPTZ NOT NULL DEFAULT now()
);
