-- Sayings for any family, not just ours. A family has kids and members; people join by one-time
-- invite links; a family can share its sayings with another, which that family must accept.

CREATE TABLE families (
    id          UUID PRIMARY KEY,
    name        TEXT        NOT NULL,
    created_by  TEXT        NOT NULL,
    created_at  TIMESTAMPTZ NOT NULL DEFAULT now(),
    -- The family every entry belonged to before there were families. People granted Sayings
    -- (the family group) join it the first time they open the app.
    founding    BOOLEAN     NOT NULL DEFAULT false
);
CREATE UNIQUE INDEX families_one_founding ON families (founding) WHERE founding;

CREATE TABLE children (
    id          UUID PRIMARY KEY,
    family_id   UUID        NOT NULL REFERENCES families(id) ON DELETE CASCADE,
    name        TEXT        NOT NULL,
    birth_date  DATE,
    created_at  TIMESTAMPTZ NOT NULL DEFAULT now()
);
CREATE INDEX children_family ON children (family_id);

CREATE TABLE members (
    family_id   UUID        NOT NULL REFERENCES families(id) ON DELETE CASCADE,
    email       TEXT        NOT NULL CHECK (email = lower(email)),
    joined_at   TIMESTAMPTZ NOT NULL DEFAULT now(),
    PRIMARY KEY (family_id, email)
);
CREATE INDEX members_email ON members (email);

-- One-time links: join a family, start a new family (sent by a member of `family_id`), or see
-- `family_id`'s sayings (accepted on behalf of the opener's family).
CREATE TABLE invites (
    token       TEXT PRIMARY KEY,
    kind        TEXT        NOT NULL CHECK (kind IN ('join', 'new_family', 'share')),
    family_id   UUID        NOT NULL REFERENCES families(id) ON DELETE CASCADE,
    created_by  TEXT        NOT NULL,
    created_at  TIMESTAMPTZ NOT NULL DEFAULT now(),
    expires_at  TIMESTAMPTZ NOT NULL,
    used_by     TEXT,
    used_at     TIMESTAMPTZ
);
CREATE INDEX invites_family ON invites (family_id);

-- `from_family` lets `to_family` see its sayings. The share link was from's consent; a member of
-- `to_family` opening it and choosing to include them was to's. Deleting the row, from either
-- side, stops it.
CREATE TABLE shares (
    from_family UUID        NOT NULL REFERENCES families(id) ON DELETE CASCADE,
    to_family   UUID        NOT NULL REFERENCES families(id) ON DELETE CASCADE,
    accepted_by TEXT        NOT NULL,
    created_at  TIMESTAMPTZ NOT NULL DEFAULT now(),
    PRIMARY KEY (from_family, to_family),
    CHECK (from_family <> to_family)
);
CREATE INDEX shares_to ON shares (to_family);

-- Existing entries get their family at startup (see FamilyStore.adoptOrphans), from settings
-- that aren't in this public repo.
ALTER TABLE entries
    ADD COLUMN family_id UUID REFERENCES families(id) ON DELETE CASCADE,
    ADD COLUMN child_id  UUID REFERENCES children(id) ON DELETE SET NULL;
CREATE INDEX entries_family ON entries (family_id, created_at DESC);
