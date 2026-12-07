-- One row per month's lunch menu, with the PDF it was read from (a few hundred KB), so anyone can
-- check the original and a month can be read again.
CREATE TABLE menus (
  month       date PRIMARY KEY CHECK (extract(day FROM month) = 1),
  source_url  text NOT NULL,
  pdf         bytea NOT NULL,
  daily_note  text,
  read_by     text NOT NULL,
  read_at     timestamptz NOT NULL DEFAULT now()
);

CREATE TABLE lunch_days (
  day         date PRIMARY KEY,
  month       date NOT NULL REFERENCES menus (month) ON DELETE CASCADE,
  no_school   boolean NOT NULL DEFAULT false,
  items       text[] NOT NULL DEFAULT '{}',
  vegetarian  boolean NOT NULL DEFAULT false,
  allergens   text[] NOT NULL DEFAULT '{}',
  note        text
);
