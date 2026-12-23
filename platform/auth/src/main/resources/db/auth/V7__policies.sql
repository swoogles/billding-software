-- Who gets into an app, where an admin has changed it from what the app's code says. No row: the
-- app's own rule. Admins, and anyone granted 'all' or 'app:<name>', get in whatever this says.
CREATE TABLE app_policies (
  app     TEXT        PRIMARY KEY CHECK (app ~ '^[a-z0-9-]+$'),
  anyone  BOOLEAN     NOT NULL,              -- anyone signed in
  groups  TEXT[]      NOT NULL DEFAULT '{}', -- or people in these groups
  set_by  TEXT        NOT NULL,
  set_at  TIMESTAMPTZ NOT NULL DEFAULT now()
);
-- What someone asking to get in says about how they know us.
ALTER TABLE access_requests ADD COLUMN reason TEXT NOT NULL DEFAULT '' CHECK (length(reason) <= 1000);
-- Admins' browsers to tell when someone asks. The address is the browser's own push service's; it
-- takes only messages signed with our key.
CREATE TABLE request_alerts (
  endpoint TEXT        PRIMARY KEY CHECK (length(endpoint) <= 4096),
  email    TEXT        NOT NULL CHECK (email = lower(email)),
  added_at TIMESTAMPTZ NOT NULL DEFAULT now()
);
