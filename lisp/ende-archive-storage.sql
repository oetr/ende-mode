CREATE TABLE manifests (
  id INTEGER PRIMARY KEY, hash TEXT NOT NULL UNIQUE, size INTEGER NOT NULL CHECK(size>=0)
);
CREATE TABLE chunks (
  id INTEGER PRIMARY KEY, hash BLOB NOT NULL UNIQUE,
  size INTEGER NOT NULL CHECK(size BETWEEN 0 AND 32768),
  codec INTEGER NOT NULL CHECK(codec IN (0,1)), data BLOB NOT NULL
);
CREATE TABLE parts (
  blob INTEGER NOT NULL REFERENCES manifests, ordinal INTEGER NOT NULL,
  chunk INTEGER NOT NULL REFERENCES chunks, start INTEGER NOT NULL, size INTEGER NOT NULL,
  PRIMARY KEY(blob,ordinal)
) WITHOUT ROWID;
CREATE VIEW blobs AS
  SELECT m.hash,
    (SELECT ende_unpack(m.hash,m.size,ordinal,start,n,raw,codec,data) FROM
      (SELECT p.ordinal,p.start,p.size AS n,c.size AS raw,c.codec,c.data
         FROM parts p JOIN chunks c ON c.id=p.chunk
        WHERE p.blob=m.id ORDER BY p.ordinal)) AS bytes
  FROM manifests m;
