-- Each list's own look (Phase 2 #6): groceries (the fixed list), shopping (another store list,
-- drawn like Groceries: sections, aisles, trips), packing (a flat checklist, unchecked all at once
-- for the next trip), gifts (grouped by person) and todo (checked ones fold under "Done").
-- Lists made before this were drawn like Groceries, so they become shopping lists.
ALTER TABLE lists DROP CONSTRAINT lists_kind_check;
UPDATE lists SET kind = 'shopping' WHERE kind = 'custom';
ALTER TABLE lists ALTER COLUMN kind SET DEFAULT 'shopping';
ALTER TABLE lists ADD CONSTRAINT lists_kind_check CHECK (kind IN ('groceries', 'shopping', 'packing', 'gifts', 'todo'));

-- Who a gift is for ("Ana: scarf" is the gift "scarf" for Ana); '' everywhere else. Kept apart
-- from section, so a list can change kind and keep its grocery sections.
ALTER TABLE items ADD COLUMN grp TEXT NOT NULL DEFAULT '';

-- Each person's settings (grocery mode or all lists): platform/db's UserDocs, which would make
-- the table itself; made here too so the schema reads whole.
CREATE TABLE IF NOT EXISTS user_docs (
    email      TEXT        PRIMARY KEY,
    body       JSONB       NOT NULL,
    updated_at TIMESTAMPTZ NOT NULL DEFAULT now()
);
