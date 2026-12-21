-- The family calendar's private iCal address. It works as a password, so it lives here and not in
-- the settings JSON (which agents can read).
ALTER TABLE settings ADD COLUMN calendar_url text;
