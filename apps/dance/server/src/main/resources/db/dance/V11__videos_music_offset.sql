-- Where the piece's song lines up with a video (the song's time at the video's start), so the video
-- can play muted with the song from the dancer's phone. NULL: the video plays its own sound.
ALTER TABLE videos ADD COLUMN music_offset DOUBLE PRECISION;
