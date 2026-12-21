-- The name the person goes by on the account they signed in with (GitHub's profile name), for
-- apps to show instead of a login or an email address.
ALTER TABLE auth.identities ADD COLUMN name text;
