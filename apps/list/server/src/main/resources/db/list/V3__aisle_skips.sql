-- Skip on the aisle prompt: that item isn't asked about again at that store (like a lock with no
-- aisle). Locking an aisle later, from the item's Sheet, clears it.
CREATE TABLE aisle_skips (
    store TEXT NOT NULL,
    key   TEXT NOT NULL,
    PRIMARY KEY (store, key)
);
