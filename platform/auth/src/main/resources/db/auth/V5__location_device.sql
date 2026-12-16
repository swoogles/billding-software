-- One opted-in browser per account. No coordinates or location history.
CREATE TABLE location_device (
  email text PRIMARY KEY,
  device_hash text NOT NULL
);
