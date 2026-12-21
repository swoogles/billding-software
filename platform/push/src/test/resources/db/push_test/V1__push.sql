-- The tables WebPush and PushSubscriptions document for an app's own migrations.
CREATE TABLE push_key (
  singleton boolean PRIMARY KEY CHECK (singleton),
  public_key bytea NOT NULL,
  private_key bytea NOT NULL
);
CREATE TABLE push_subscriptions (owner text PRIMARY KEY, endpoint bytea NOT NULL);
