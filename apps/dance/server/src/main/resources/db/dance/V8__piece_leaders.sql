-- Who leads each piece, chosen by an admin in the dance app: they post its videos, to-dos and cues.
-- Emails are canonical (platform Emails.canonical), so Google and emailed-link sign-ins match.
CREATE TABLE piece_leaders (
    piece      TEXT        NOT NULL,
    email      TEXT        NOT NULL,
    added_by   TEXT        NOT NULL,
    added_at   TIMESTAMPTZ NOT NULL DEFAULT now(),
    PRIMARY KEY (piece, email)
);

-- Everyone who has opened the dance app signed in, so the admin can pick a leader from a list.
CREATE TABLE dancers_seen (
    email      TEXT        PRIMARY KEY,
    first_seen TIMESTAMPTZ NOT NULL DEFAULT now(),
    last_seen  TIMESTAMPTZ NOT NULL DEFAULT now()
);
