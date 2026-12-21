-- TRMNL displays that have called /api/setup. A display shows a claim code until someone in the
-- family claims it, so a stranger's device pointed here sees nothing of ours.
CREATE TABLE devices (
  mac            text PRIMARY KEY,
  api_key        text NOT NULL UNIQUE,
  friendly_id    text NOT NULL UNIQUE,
  model          text NOT NULL DEFAULT '',
  firmware       text NOT NULL DEFAULT '',
  claimed_by     text,
  claimed_at     timestamptz,
  last_seen_at   timestamptz,
  battery_volts  double precision,
  wifi_rssi      integer,
  showing        text,
  created_at     timestamptz NOT NULL DEFAULT now()
);

-- The household's settings (one row) and the quick message's photo, already dithered for the
-- screen (an 800x480 1-bit PNG, a few dozen KB).
CREATE TABLE settings (
  id             integer PRIMARY KEY CHECK (id = 1),
  config         jsonb NOT NULL,
  message_photo  bytea,
  updated_by     text NOT NULL,
  updated_at     timestamptz NOT NULL DEFAULT now()
);
