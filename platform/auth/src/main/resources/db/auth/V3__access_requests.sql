-- Someone signed in but turned away by an app's gate: what they asked for, so an admin can let
-- them in with one tap instead of hearing about it some other way.
CREATE TABLE access_requests (
  email        TEXT        NOT NULL CHECK (email = lower(email)),
  app          TEXT        NOT NULL,
  requested_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  PRIMARY KEY (email, app)
);
