-- One spelling per mailbox: Gmail ignores dots before the @, and googlemail.com is gmail.com.
-- Must agree with platform/hosting's Emails.canonical, which new rows already go through.
CREATE OR REPLACE FUNCTION canonical_email(e text) RETURNS text LANGUAGE sql IMMUTABLE AS $$
  SELECT CASE
    WHEN lower(trim(e)) ~ '^[^@]+@(gmail|googlemail)\.com$'
      THEN replace(split_part(lower(trim(e)), '@', 1), '.', '') || '@gmail.com'
    ELSE lower(trim(e))
  END
$$;

UPDATE scripts SET owner = canonical_email(owner) WHERE owner <> canonical_email(owner);
