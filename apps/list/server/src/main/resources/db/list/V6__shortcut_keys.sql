-- Siri & Shortcuts (Phase 2 #1): each person's one Shortcut key, which can only add items through
-- POST /shortcut/add. Only the key's SHA-256 is kept (base64url); the key itself is shown once.
-- Making a new key replaces the row; Turn off key deletes it.
CREATE TABLE shortcut_keys (
    email      TEXT        PRIMARY KEY,
    key_hash   TEXT        NOT NULL UNIQUE,
    created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
    used_at    TIMESTAMPTZ
);
