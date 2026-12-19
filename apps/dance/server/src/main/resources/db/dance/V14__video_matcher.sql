-- Which version of AudioSync made each video, so a better matcher can try again on the ones an
-- older version couldn't line up with the song.
ALTER TABLE videos ADD COLUMN matcher INT NOT NULL DEFAULT 1;
