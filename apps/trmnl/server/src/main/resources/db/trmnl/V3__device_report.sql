-- More of what a display reports on each wake: battery percent (the TRMNL X says it; for the OG
-- it's estimated from the voltage), whether it's charging, and its screen size.
ALTER TABLE devices
  ADD COLUMN battery_percent integer,
  ADD COLUMN charging        boolean,
  ADD COLUMN width           integer,
  ADD COLUMN height          integer;
