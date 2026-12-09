-- Gift exchanges, each run by its organizer. Everyone sees only the exchanges they're in, and
-- nobody (the organizer included) ever sees who gives to whom except their own assignment.
CREATE TABLE exchanges (
  id          uuid PRIMARY KEY,
  name        text NOT NULL,
  organizer   text NOT NULL,             -- the organizer's email, lowercased
  budget      text NOT NULL DEFAULT '',  -- e.g. "$200"; empty for none
  created_at  timestamptz NOT NULL DEFAULT now()
);

CREATE TABLE members (
  exchange_id uuid NOT NULL REFERENCES exchanges (id) ON DELETE CASCADE,
  email       text NOT NULL,             -- lowercased; how they sign in
  name        text NOT NULL,
  household   text NOT NULL,             -- never drawn within a household
  PRIMARY KEY (exchange_id, email)
);

-- One draw per exchange per year, kept, so wishes and gifts can be tracked through the season.
CREATE TABLE draws (
  id          uuid PRIMARY KEY,
  exchange_id uuid NOT NULL REFERENCES exchanges (id) ON DELETE CASCADE,
  year        int NOT NULL,
  letter      text NOT NULL,
  budget      text NOT NULL,
  drawn_by    text NOT NULL,
  drawn_at    timestamptz NOT NULL DEFAULT now(),
  UNIQUE (exchange_id, year)
);

-- Names are copied in at the draw, so a later change to the members list doesn't rewrite history.
CREATE TABLE assignments (
  draw_id        uuid NOT NULL REFERENCES draws (id) ON DELETE CASCADE,
  giver_email    text NOT NULL,
  giver_name     text NOT NULL,
  receiver_email text NOT NULL,
  receiver_name  text NOT NULL,
  emailed_at     timestamptz,             -- the assignment letter went out
  send_failures  int NOT NULL DEFAULT 0,
  bought_at      timestamptz,             -- the giver marked the gift bought
  wishes_told_at timestamptz,             -- the giver was told their recipient's list is in
  PRIMARY KEY (draw_id, giver_email),
  UNIQUE (draw_id, receiver_email)
);

CREATE TABLE wishes (
  draw_id    uuid NOT NULL REFERENCES draws (id) ON DELETE CASCADE,
  email      text NOT NULL,
  wishes     text NOT NULL,
  updated_at timestamptz NOT NULL DEFAULT now(),
  PRIMARY KEY (draw_id, email)
);

-- Reminders sent, so nobody is nagged twice in a day.
CREATE TABLE nudges (
  draw_id uuid NOT NULL REFERENCES draws (id) ON DELETE CASCADE,
  email   text NOT NULL,
  kind    text NOT NULL,                  -- 'wishes' or 'buy'
  sent_at timestamptz NOT NULL DEFAULT now()
);
CREATE INDEX nudges_recent ON nudges (draw_id, email, kind, sent_at);
