-- Removing a video hides it, so Undo can bring it back in place; nothing reads removed rows.
ALTER TABLE videos ADD COLUMN removed_at TIMESTAMPTZ;
