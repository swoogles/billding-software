-- One spelling per mailbox: Gmail ignores dots before the @, and googlemail.com is gmail.com.
-- Must agree with platform/hosting's Emails.canonical, which new rows already go through.
CREATE OR REPLACE FUNCTION canonical_email(e text) RETURNS text LANGUAGE sql IMMUTABLE AS $$
  SELECT CASE
    WHEN lower(trim(e)) ~ '^[^@]+@(gmail|googlemail)\.com$'
      THEN replace(split_part(lower(trim(e)), '@', 1), '.', '') || '@gmail.com'
    ELSE lower(trim(e))
  END
$$;

UPDATE entries SET author_email = canonical_email(author_email) WHERE author_email <> canonical_email(author_email);
UPDATE families SET created_by = canonical_email(created_by) WHERE created_by <> canonical_email(created_by);
UPDATE invites SET created_by = canonical_email(created_by) WHERE created_by <> canonical_email(created_by);
UPDATE invites SET used_by = canonical_email(used_by) WHERE used_by <> canonical_email(used_by);
UPDATE shares SET accepted_by = canonical_email(accepted_by) WHERE accepted_by <> canonical_email(accepted_by);
DELETE FROM members WHERE ctid IN (
  SELECT ctid FROM (SELECT ctid, row_number() OVER (PARTITION BY family_id, canonical_email(email) ORDER BY (email = canonical_email(email)) DESC, ctid) AS rn FROM members) x WHERE rn > 1);
UPDATE members SET email = canonical_email(email) WHERE email <> canonical_email(email);
