-- People who mustn't draw each other, set by the exchange's organizer: one row per direction
-- (giver won't draw receiver); "both ways" is two rows. Last year's pairs are avoided too, from
-- the draws table, without being stored here.
CREATE TABLE never_pairs (
  exchange_id    uuid NOT NULL REFERENCES exchanges (id) ON DELETE CASCADE,
  giver_email    text NOT NULL,
  receiver_email text NOT NULL,
  PRIMARY KEY (exchange_id, giver_email, receiver_email)
);
