CREATE TABLE people (
  owner text PRIMARY KEY,
  revision uuid NOT NULL,
  content bytea NOT NULL,
  next_prompt timestamptz,
  endpoint bytea
);
CREATE INDEX prompts_due ON people(next_prompt) WHERE next_prompt IS NOT NULL;

CREATE TABLE documents (
  owner text REFERENCES people(owner) ON DELETE CASCADE,
  id uuid NOT NULL,
  content bytea NOT NULL,
  PRIMARY KEY(owner, id)
);

CREATE TABLE push_key (
  singleton boolean PRIMARY KEY CHECK (singleton),
  public_key bytea NOT NULL,
  private_key bytea NOT NULL
);
