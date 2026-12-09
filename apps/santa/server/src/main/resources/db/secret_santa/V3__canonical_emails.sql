-- One spelling per mailbox: Gmail ignores dots before the @, and googlemail.com is gmail.com.
-- Must agree with platform/hosting's Emails.canonical, which new rows already go through.
CREATE OR REPLACE FUNCTION canonical_email(e text) RETURNS text LANGUAGE sql IMMUTABLE AS $$
  SELECT CASE
    WHEN lower(trim(e)) ~ '^[^@]+@(gmail|googlemail)\.com$'
      THEN replace(split_part(lower(trim(e)), '@', 1), '.', '') || '@gmail.com'
    ELSE lower(trim(e))
  END
$$;

UPDATE exchanges SET organizer = canonical_email(organizer) WHERE organizer <> canonical_email(organizer);
UPDATE draws SET drawn_by = canonical_email(drawn_by) WHERE drawn_by <> canonical_email(drawn_by);
DELETE FROM members WHERE ctid IN (
  SELECT ctid FROM (SELECT ctid, row_number() OVER (PARTITION BY exchange_id, canonical_email(email) ORDER BY (email = canonical_email(email)) DESC, ctid) AS rn FROM members) x WHERE rn > 1);
UPDATE members SET email = canonical_email(email) WHERE email <> canonical_email(email);
DELETE FROM wishes WHERE ctid IN (
  SELECT ctid FROM (SELECT ctid, row_number() OVER (PARTITION BY draw_id, canonical_email(email) ORDER BY (email = canonical_email(email)) DESC, updated_at DESC, ctid) AS rn FROM wishes) x WHERE rn > 1);
UPDATE wishes SET email = canonical_email(email) WHERE email <> canonical_email(email);
DELETE FROM never_pairs WHERE ctid IN (
  SELECT ctid FROM (SELECT ctid, row_number() OVER (PARTITION BY exchange_id, canonical_email(giver_email), canonical_email(receiver_email) ORDER BY (giver_email = canonical_email(giver_email) AND receiver_email = canonical_email(receiver_email)) DESC, ctid) AS rn FROM never_pairs) x WHERE rn > 1);
UPDATE never_pairs SET giver_email = canonical_email(giver_email), receiver_email = canonical_email(receiver_email) WHERE giver_email <> canonical_email(giver_email) OR receiver_email <> canonical_email(receiver_email);
UPDATE assignments SET giver_email = canonical_email(giver_email) WHERE ctid IN (
  SELECT ctid FROM (SELECT ctid, giver_email, row_number() OVER (PARTITION BY draw_id, canonical_email(giver_email) ORDER BY (giver_email = canonical_email(giver_email)) DESC, ctid) AS rn FROM assignments) x
  WHERE rn = 1 AND giver_email <> canonical_email(giver_email));
UPDATE assignments SET receiver_email = canonical_email(receiver_email) WHERE ctid IN (
  SELECT ctid FROM (SELECT ctid, receiver_email, row_number() OVER (PARTITION BY draw_id, canonical_email(receiver_email) ORDER BY (receiver_email = canonical_email(receiver_email)) DESC, ctid) AS rn FROM assignments) x
  WHERE rn = 1 AND receiver_email <> canonical_email(receiver_email));
UPDATE nudges SET email = canonical_email(email) WHERE email <> canonical_email(email);
