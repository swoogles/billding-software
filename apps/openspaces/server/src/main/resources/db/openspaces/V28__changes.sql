-- The Blood version (billding-blood) changes the same event. This says when any part of it has changed, whoever
-- did it: a server that keeps a part in memory loads it again once its version has moved. Triggers move them, so no
-- writer has to remember to.
--
-- Anything that changes the event, in either version, first takes this in its transaction, then looks at what's in the
-- tables, then writes. Two people can't then have one room at one time:
--   SELECT pg_advisory_xact_lock(hashtext('openspaces board'));
CREATE TABLE changes (
    part    TEXT PRIMARY KEY,
    version BIGINT NOT NULL DEFAULT 0
);
INSERT INTO changes (part) VALUES ('discussions'), ('lightning_talks'), ('hackathon_projects'), ('activities');

-- The Blood version names every table with its schema, so this can't count on the caller's search_path.
CREATE FUNCTION note_change() RETURNS TRIGGER LANGUAGE plpgsql SET search_path FROM CURRENT AS $$
BEGIN
    UPDATE changes SET version = version + 1 WHERE part = TG_ARGV[0];
    RETURN NULL;
END;
$$;

CREATE TRIGGER note_change AFTER INSERT OR UPDATE OR DELETE OR TRUNCATE ON rooms
    FOR EACH STATEMENT EXECUTE FUNCTION note_change('discussions');
CREATE TRIGGER note_change AFTER INSERT OR UPDATE OR DELETE OR TRUNCATE ON time_slots
    FOR EACH STATEMENT EXECUTE FUNCTION note_change('discussions');
CREATE TRIGGER note_change AFTER INSERT OR UPDATE OR DELETE OR TRUNCATE ON discussions
    FOR EACH STATEMENT EXECUTE FUNCTION note_change('discussions');
CREATE TRIGGER note_change AFTER INSERT OR UPDATE OR DELETE OR TRUNCATE ON topic_votes
    FOR EACH STATEMENT EXECUTE FUNCTION note_change('discussions');
CREATE TRIGGER note_change AFTER INSERT OR UPDATE OR DELETE OR TRUNCATE ON lightning_talks
    FOR EACH STATEMENT EXECUTE FUNCTION note_change('lightning_talks');
CREATE TRIGGER note_change AFTER INSERT OR UPDATE OR DELETE OR TRUNCATE ON hackathon_projects
    FOR EACH STATEMENT EXECUTE FUNCTION note_change('hackathon_projects');
CREATE TRIGGER note_change AFTER INSERT OR UPDATE OR DELETE OR TRUNCATE ON hackathon_project_members
    FOR EACH STATEMENT EXECUTE FUNCTION note_change('hackathon_projects');
CREATE TRIGGER note_change AFTER INSERT OR UPDATE OR DELETE OR TRUNCATE ON activities
    FOR EACH STATEMENT EXECUTE FUNCTION note_change('activities');
CREATE TRIGGER note_change AFTER INSERT OR UPDATE OR DELETE OR TRUNCATE ON activity_interest
    FOR EACH STATEMENT EXECUTE FUNCTION note_change('activities');
CREATE TRIGGER note_change AFTER INSERT OR UPDATE OR DELETE OR TRUNCATE ON activity_dismissal
    FOR EACH STATEMENT EXECUTE FUNCTION note_change('activities');
