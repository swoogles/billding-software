-- One spelling per mailbox: Gmail ignores dots before the @, and googlemail.com is gmail.com.
-- Must agree with platform/hosting's Emails.canonical, which new rows already go through.
CREATE OR REPLACE FUNCTION canonical_email(e text) RETURNS text LANGUAGE sql IMMUTABLE AS $$
  SELECT CASE
    WHEN lower(trim(e)) ~ '^[^@]+@(gmail|googlemail)\.com$'
      THEN replace(split_part(lower(trim(e)), '@', 1), '.', '') || '@gmail.com'
    ELSE lower(trim(e))
  END
$$;

DELETE FROM grants WHERE ctid IN (
  SELECT ctid FROM (SELECT ctid, row_number() OVER (PARTITION BY target, canonical_email(email) ORDER BY (email = canonical_email(email)) DESC, ctid) AS rn FROM grants) x WHERE rn > 1);
UPDATE grants SET email = canonical_email(email) WHERE email <> canonical_email(email);
DELETE FROM access_requests WHERE ctid IN (
  SELECT ctid FROM (SELECT ctid, row_number() OVER (PARTITION BY app, canonical_email(email) ORDER BY (email = canonical_email(email)) DESC, ctid) AS rn FROM access_requests) x WHERE rn > 1);
UPDATE access_requests SET email = canonical_email(email) WHERE email <> canonical_email(email);
UPDATE identities SET email = canonical_email(email) WHERE email <> canonical_email(email);
