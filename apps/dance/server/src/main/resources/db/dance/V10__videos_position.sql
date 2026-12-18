-- Leaders put the videos in order on the page; existing ones keep the order they were added in.
ALTER TABLE videos ADD COLUMN position INT NOT NULL DEFAULT 0;
UPDATE videos SET position = ordered.n
FROM (SELECT id, row_number() OVER (ORDER BY created_at) AS n FROM videos) AS ordered
WHERE videos.id = ordered.id;
