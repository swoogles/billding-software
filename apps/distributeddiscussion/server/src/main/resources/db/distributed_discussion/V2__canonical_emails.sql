-- One spelling per mailbox: Gmail ignores dots before the @, and googlemail.com is gmail.com.
-- Must agree with platform/hosting's Emails.canonical, which new rows already go through.
CREATE OR REPLACE FUNCTION canonical_email(e text) RETURNS text LANGUAGE sql IMMUTABLE AS $$
  SELECT CASE
    WHEN lower(trim(e)) ~ '^[^@]+@(gmail|googlemail)\.com$'
      THEN replace(split_part(lower(trim(e)), '@', 1), '.', '') || '@gmail.com'
    ELSE lower(trim(e))
  END
$$;

-- Two participant rows for one person each own discussions and recordings, so they aren't merged.
UPDATE participants SET email = canonical_email(email) WHERE ctid IN (
  SELECT ctid FROM (SELECT ctid, email, row_number() OVER (PARTITION BY canonical_email(email) ORDER BY (email = canonical_email(email)) DESC, ctid) AS rn FROM participants) x
  WHERE rn = 1 AND email <> canonical_email(email));
