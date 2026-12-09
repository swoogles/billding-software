-- People's own scripts, private to whoever added them. The public-domain plays are files in the
-- app's resources, not rows.
CREATE TABLE scripts (
  id          uuid PRIMARY KEY,
  owner       text NOT NULL,           -- the owner's email, lowercased
  title       text NOT NULL,
  body        text NOT NULL,           -- the script format (see Script.scala)
  created_at  timestamptz NOT NULL DEFAULT now(),
  updated_at  timestamptz NOT NULL DEFAULT now()
);
CREATE INDEX scripts_owner ON scripts (owner, updated_at DESC);
