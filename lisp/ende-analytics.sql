-- Only local integer keys are used for joins. run/request/attempt are
-- stable archive IDs; the source's rowids need not survive a VACUUM.
CREATE TABLE origin (archive TEXT NOT NULL, format INTEGER NOT NULL, built REAL NOT NULL);
CREATE TABLE agents (
  id INTEGER PRIMARY KEY, run TEXT NOT NULL, task INTEGER, parent INTEGER, parent_call TEXT,
  kind TEXT, role TEXT, started REAL, finished REAL, status TEXT
);
INSERT INTO agents
  SELECT r.rowid,r.id,NULL,p.rowid,r.parent_call,r.kind,c.role,r.started,r.finished,r.status
    FROM archive.runs r LEFT JOIN context c ON c.run=r.id
    LEFT JOIN archive.tools t ON t.id=r.parent_call
    LEFT JOIN archive.attempts a ON a.id=t.attempt
    LEFT JOIN archive.requests q ON q.id=a.request
    LEFT JOIN archive.runs p ON p.id=q.run;
CREATE INDEX agent_parent ON agents(parent);
WITH RECURSIVE tree(id,task) AS (
  SELECT id,id FROM agents WHERE parent IS NULL
  UNION ALL SELECT a.id,t.task FROM tree t JOIN agents a ON a.parent=t.id
)
UPDATE agents SET task=(SELECT task FROM tree WHERE tree.id=agents.id);
CREATE INDEX agent_task ON agents(task,started);

-- A missing conversation ID is not evidence that two tasks belong together.
CREATE TABLE tasks (
  id INTEGER PRIMARY KEY, session INTEGER NOT NULL, project TEXT, source TEXT,
  conversation TEXT, question TEXT, org_request TEXT, kind TEXT, started REAL, finished REAL, status TEXT
);
INSERT INTO tasks
  SELECT a.id,min(a.id) OVER (PARTITION BY coalesce(c.project,r.directory),r.source,c.conversation,
                                          CASE WHEN c.conversation IS NULL THEN a.id END),
         coalesce(c.project,r.directory),r.source,c.conversation,c.question,c.org_request,
         a.kind,a.started,a.finished,a.status
    FROM agents a JOIN archive.runs r ON r.rowid=a.id LEFT JOIN context c ON c.run=r.id
   WHERE a.parent IS NULL;
CREATE INDEX session_tasks ON tasks(session,started);
CREATE TABLE sessions (id INTEGER PRIMARY KEY, project TEXT, source TEXT, conversation TEXT,
                       started REAL, last_started REAL, tasks INTEGER);
INSERT INTO sessions
  SELECT session,project,source,conversation,min(started),max(started),count(*) FROM tasks GROUP BY session;
CREATE INDEX session_project ON sessions(project,started);
CREATE VIEW projects AS SELECT project,count(*) AS sessions,sum(tasks) AS tasks FROM sessions GROUP BY project;

CREATE TABLE configurations (id INTEGER PRIMARY KEY, settings TEXT NOT NULL UNIQUE);
INSERT INTO configurations(settings) SELECT DISTINCT settings FROM archive.requests WHERE settings IS NOT NULL;
CREATE TABLE requests (
  id INTEGER PRIMARY KEY, request TEXT NOT NULL, agent INTEGER NOT NULL, ordinal INTEGER,
  phase TEXT, config INTEGER, started REAL, finished REAL
);
INSERT INTO requests
  SELECT q.rowid,q.id,r.rowid,q.ordinal,q.phase,c.id,q.started,q.finished
    FROM archive.requests q JOIN archive.runs r ON r.id=q.run LEFT JOIN configurations c ON c.settings=q.settings;
CREATE UNIQUE INDEX request_order ON requests(agent,ordinal);
CREATE VIEW compactions AS SELECT * FROM requests WHERE phase='compact';

-- Batch sends belong to a submission, not to an arbitrary member.
CREATE TEMP TABLE sends AS
  SELECT attempt,submission,min(time) AS sent FROM archive.events
   WHERE kind='send' GROUP BY attempt,submission;
CREATE INDEX temp.sent_attempt ON sends(attempt) WHERE attempt IS NOT NULL;
CREATE INDEX temp.sent_batch ON sends(submission) WHERE submission IS NOT NULL;
CREATE TABLE attempts (
  id INTEGER PRIMARY KEY, attempt TEXT NOT NULL, request INTEGER NOT NULL, ordinal INTEGER,
  started REAL, sent REAL, finished REAL, status TEXT
);
INSERT INTO attempts
  SELECT a.rowid,a.id,q.rowid,a.ordinal,a.started,coalesce(s.sent,b.sent),a.finished,a.status
    FROM archive.attempts a JOIN archive.requests q ON q.id=a.request
    LEFT JOIN sends s ON s.attempt=a.id LEFT JOIN sends b ON b.submission=a.submission;
CREATE UNIQUE INDEX attempt_order ON attempts(request,ordinal);
DROP TABLE sends;
