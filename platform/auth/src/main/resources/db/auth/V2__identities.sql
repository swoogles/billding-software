-- Every account someone has signed in with, linked to them by its verified email. Lets an app
-- prefer one provider's identity (OpenSpaces: the GitHub login) whichever way someone signed in.
CREATE TABLE identities (
  provider   TEXT        NOT NULL,                      -- 'github', 'google'
  subject    TEXT        NOT NULL,                      -- the provider's stable account id
  email      TEXT        NOT NULL CHECK (email = lower(email)),
  login      TEXT,                                      -- the provider's username, if it has one
  last_seen  TIMESTAMPTZ NOT NULL DEFAULT now(),
  PRIMARY KEY (provider, subject)
);
CREATE INDEX identities_email ON identities (email);
