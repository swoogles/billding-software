-- Who may take part is central sign-in's business now (a grant for OpenSpaces, at
-- auth.<domain>/admin); OpenSpaces no longer keeps its own approval list.
ALTER TABLE users DROP COLUMN approved;
