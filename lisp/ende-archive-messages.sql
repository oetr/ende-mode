CREATE TABLE message_rows (
  stream TEXT NOT NULL REFERENCES requests, direction TEXT NOT NULL,
  ordinal INTEGER NOT NULL CHECK(ordinal>=0), role TEXT,
  payload TEXT NOT NULL REFERENCES manifests(hash), content TEXT REFERENCES manifests(hash),
  PRIMARY KEY(stream,direction,ordinal)
) WITHOUT ROWID;
CREATE TABLE message_ranges (
  request TEXT NOT NULL REFERENCES requests, direction TEXT NOT NULL,
  stream TEXT NOT NULL, last INTEGER NOT NULL,
  PRIMARY KEY(request,direction),
  FOREIGN KEY(stream,direction,last) REFERENCES message_rows
) WITHOUT ROWID;
CREATE VIEW messages(request,direction,ordinal,role,payload,content) AS
  SELECT r.request,r.direction,m.ordinal,m.role,m.payload,m.content
    FROM message_ranges r JOIN message_rows m
      ON m.stream=r.stream AND m.direction=r.direction AND m.ordinal<=r.last;
CREATE TABLE guidance (
  seq INTEGER PRIMARY KEY, run TEXT NOT NULL REFERENCES runs, after_ordinal INTEGER NOT NULL,
  time REAL NOT NULL, payload TEXT NOT NULL REFERENCES manifests(hash)
);
