-- Who may use which app. A person is their verified email, lower-cased.
-- target is one of:
--   'all'            every app
--   'group:<group>'  every app in that group, e.g. 'group:family'
--   'app:<name>'     one app, e.g. 'app:openspaces'
CREATE TABLE grants (
  email      TEXT        NOT NULL CHECK (email = lower(email)),
  target     TEXT        NOT NULL CHECK (target = 'all' OR target ~ '^(group|app):[a-z0-9-]+$'),
  granted_by TEXT        NOT NULL,
  granted_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  PRIMARY KEY (email, target)
);
