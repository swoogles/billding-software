-- Store awareness (Phase 2 #7): where each store is, saved once with "I'm at this store", so
-- Start shopping can pick the nearest one. Only stores' coordinates are kept: never where a
-- person was, and not who saved it.
ALTER TABLE stores
    ADD COLUMN lat        DOUBLE PRECISION,
    ADD COLUMN lng        DOUBLE PRECISION,
    ADD COLUMN accuracy_m DOUBLE PRECISION,
    ADD COLUMN located_at TIMESTAMPTZ;
