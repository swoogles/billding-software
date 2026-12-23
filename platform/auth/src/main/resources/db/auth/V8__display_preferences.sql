-- One setting per account and scope. The empty scope is shared by all apps.
CREATE TABLE display_preferences (
  email TEXT NOT NULL CHECK (email = lower(email)),
  scope TEXT NOT NULL CHECK (scope ~ '^[a-z0-9-]{0,48}$'),
  setting TEXT NOT NULL CHECK (setting IN ('motion', 'layout')),
  choice TEXT NOT NULL CHECK (length(choice) BETWEEN 1 AND 32),
  PRIMARY KEY (email, scope, setting),
  CHECK ((setting = 'motion') = (scope = ''))
);
