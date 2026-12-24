-- What has gone wrong in people's browsers, a row for each kind of thing in each app, and when admins
-- were last told of it. Never who it happened to. Only the Blood version (billding-blood) writes and reads it.
CREATE TABLE breakages (
  app      TEXT        NOT NULL CHECK (app ~ '^[a-z0-9-]+$'),
  stage    TEXT        NOT NULL CHECK (stage ~ '^[a-z-]{1,40}$'),
  size     TEXT        NOT NULL DEFAULT '' CHECK (length(size) <= 40),
  browser  TEXT        NOT NULL DEFAULT '' CHECK (length(browser) <= 200),
  detail   TEXT        NOT NULL DEFAULT '' CHECK (length(detail) <= 600),
  times    BIGINT      NOT NULL DEFAULT 1,
  first_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  last_at  TIMESTAMPTZ NOT NULL DEFAULT now(),
  told_at  TIMESTAMPTZ NOT NULL DEFAULT now(),
  PRIMARY KEY (app, stage)
);
