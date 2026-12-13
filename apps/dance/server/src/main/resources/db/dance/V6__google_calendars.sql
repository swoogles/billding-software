-- The organizer's encrypted publisher credential and the app-created calendar IDs.
-- No dancer tokens or calendar lists are stored.
CREATE TABLE google_calendars (
    name TEXT PRIMARY KEY,
    value TEXT NOT NULL
);
