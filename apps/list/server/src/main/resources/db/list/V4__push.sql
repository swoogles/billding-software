-- The "someone's shopping" heads-up (platform/push). push_key and push_subscriptions are the
-- tables WebPush and PushSubscriptions expect: the signing keys, made on first start, and one
-- subscription per person (no row: the heads-up is off for them), both sealed in List's vault.
CREATE TABLE push_key (
    singleton   BOOLEAN PRIMARY KEY CHECK (singleton),
    public_key  BYTEA   NOT NULL,
    private_key BYTEA   NOT NULL
);
CREATE TABLE push_subscriptions (
    owner    TEXT  PRIMARY KEY,
    endpoint BYTEA NOT NULL
);
-- Trips whose heads-up went out: at most one per trip.
CREATE TABLE heads_ups (
    trip_id TEXT        PRIMARY KEY REFERENCES trips (id),
    sent_at TIMESTAMPTZ NOT NULL DEFAULT now()
);
