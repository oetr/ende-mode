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

CREATE TABLE configurations (id INTEGER PRIMARY KEY, settings TEXT NOT NULL UNIQUE,
                             model TEXT, service TEXT, api TEXT, transport TEXT, effort TEXT);
CREATE TABLE schemas (config INTEGER, name TEXT, PRIMARY KEY(config,name)) WITHOUT ROWID;
INSERT INTO configurations(settings) SELECT DISTINCT settings FROM archive.requests WHERE settings IS NOT NULL;
CREATE TABLE requests (
  id INTEGER PRIMARY KEY, request TEXT NOT NULL, agent INTEGER NOT NULL, ordinal INTEGER,
  phase TEXT, config INTEGER, started REAL, finished REAL
);
INSERT INTO requests
  SELECT q.rowid,q.id,r.rowid,q.ordinal,q.phase,c.id,q.started,q.finished
    FROM archive.requests q JOIN archive.runs r ON r.id=q.run LEFT JOIN configurations c ON c.settings=q.settings;
CREATE UNIQUE INDEX request_order ON requests(agent,ordinal);
-- Compare logical inputs, not transport retries or the meaning of a summary.
-- No immediate work request (e.g. manual compaction) leaves retention unknown.
CREATE TABLE compactions AS
  SELECT c.*,w.id AS next_work,
         (SELECT count(*) FROM archive.messages WHERE request=c.request AND direction='input') AS input_messages,
         CASE WHEN w.id IS NOT NULL THEN
           (SELECT count(*) FROM archive.messages WHERE request=w.request AND direction='input') END AS next_messages,
         CASE WHEN w.id IS NOT NULL THEN (SELECT count(*) FROM (
           SELECT payload FROM archive.messages WHERE request=c.request AND direction='input'
           INTERSECT
           SELECT payload FROM archive.messages WHERE request=w.request AND direction='input'
         )) END AS shared_distinct_payloads
    FROM requests c LEFT JOIN requests w ON w.agent=c.agent AND w.ordinal=c.ordinal+1 AND w.phase='work'
   WHERE c.phase='compact';
CREATE UNIQUE INDEX compact_request ON compactions(id);
CREATE TABLE interventions (seq INTEGER PRIMARY KEY, agent INTEGER NOT NULL, after_ordinal INTEGER, time REAL, bytes INTEGER);
CREATE INDEX intervention_agent ON interventions(agent,time);


-- Batch sends belong to a submission, not to an arbitrary member.
CREATE TEMP TABLE sends AS
  SELECT seq,attempt,submission,time,payload FROM archive.events WHERE kind='send';
CREATE INDEX temp.sent_attempt ON sends(attempt) WHERE attempt IS NOT NULL;
CREATE INDEX temp.sent_batch ON sends(submission) WHERE submission IS NOT NULL;
CREATE TABLE attempts (
  id INTEGER PRIMARY KEY, attempt TEXT NOT NULL, request INTEGER NOT NULL, ordinal INTEGER,
  started REAL, sent REAL, finished REAL, status TEXT
);
INSERT INTO attempts
  SELECT a.rowid,a.id,q.rowid,a.ordinal,a.started,
         coalesce((SELECT min(time) FROM sends WHERE attempt=a.id),
                  (SELECT min(time) FROM sends WHERE submission=a.submission)),
         a.finished,a.status
    FROM archive.attempts a JOIN archive.requests q ON q.id=a.request;
CREATE UNIQUE INDEX attempt_order ON attempts(request,ordinal);

-- A repeated provider ID, even for an unfinished call, is ambiguous.
CREATE TEMP TABLE candidates AS
  SELECT q.agent,t.provider_id,t.rowid AS call,q.ordinal,t.finished,t.result
    FROM archive.tools t JOIN archive.attempts a ON a.id=t.attempt
    JOIN attempts x ON x.id=a.rowid JOIN requests q ON q.id=x.request
   WHERE t.provider_id<>'' GROUP BY q.agent,t.provider_id
  HAVING count(*)=1 AND t.finished IS NOT NULL AND t.result IS NOT NULL;
CREATE INDEX temp.pending_agent ON candidates(agent,ordinal);
-- Only direct requests can carry tool results. The image batch API forbids them.
CREATE TEMP VIEW wires AS
  SELECT q.agent,q.ordinal,a.rowid AS attempt,e.seq,e.time AS sent,c.api,e.payload
    FROM sends e JOIN archive.attempts a ON a.id=e.attempt
    JOIN attempts x ON x.id=a.rowid JOIN requests q ON q.id=x.request
    JOIN configurations c ON c.id=q.config
   WHERE e.payload IS NOT NULL
     AND c.api IN ('openai-responses','openai-chat-completions','anthropic-messages')
     AND EXISTS (SELECT 1 FROM candidates k WHERE k.agent=q.agent AND k.ordinal<q.ordinal);
CREATE TABLE deliveries (call INTEGER PRIMARY KEY, attempt INTEGER NOT NULL, event INTEGER NOT NULL, sent REAL NOT NULL);
CREATE INDEX delivery_attempt ON deliveries(attempt);

-- A schema in a profile is not proof of permission, selection or execution.
CREATE VIEW tool_availability AS
  SELECT q.id AS request,q.agent,q.phase,s.name FROM requests q JOIN schemas s ON s.config=q.config;
CREATE TABLE usage (attempt INTEGER PRIMARY KEY, model TEXT, provider TEXT, input_tokens INTEGER,
                    output_tokens INTEGER, cached_tokens INTEGER, cache_write_tokens INTEGER);
CREATE TABLE tool_calls (
  id INTEGER PRIMARY KEY, execution TEXT NOT NULL, attempt INTEGER NOT NULL, agent INTEGER NOT NULL,
  name TEXT, started REAL, finished REAL, status TEXT, argument_key, argument_bytes INTEGER, result_bytes INTEGER,
  reply_ok INTEGER, exit_code INTEGER, operation_ok INTEGER, truncated INTEGER
);
CREATE INDEX tool_order ON tool_calls(agent,started);
CREATE INDEX tool_attempt ON tool_calls(attempt,name);
CREATE INDEX tool_by_name ON tool_calls(name,started);
CREATE INDEX passed_commands ON tool_calls(agent,name,argument_key,started)
  WHERE operation_ok=1 AND status='succeeded' AND reply_ok=1;
CREATE TABLE file_access (call INTEGER, path TEXT, operation TEXT, version TEXT,
                          start_line INTEGER, char_offset INTEGER, end_line INTEGER);
CREATE INDEX file_path ON file_access(path,version);
CREATE INDEX file_call ON file_access(call);
CREATE TABLE errors (attempt INTEGER NOT NULL, call INTEGER, source TEXT NOT NULL, category TEXT NOT NULL);
CREATE INDEX error_category ON errors(category,attempt);
CREATE INDEX error_call ON errors(call);

CREATE VIEW tool_activity AS
  SELECT t.project,t.session,t.id AS task,g.role,q.id AS request,q.phase,c.model,c.service,
         CASE WHEN x.finished>=x.started THEN 1000*(x.finished-x.started) END AS duration_ms,x.*
    FROM tool_calls x JOIN attempts a ON a.id=x.attempt JOIN requests q ON q.id=a.request
    JOIN agents g ON g.id=q.agent JOIN tasks t ON t.id=g.task LEFT JOIN configurations c ON c.id=q.config;
CREATE VIEW tool_sequences AS
  SELECT id AS call,agent,name,lead(name) OVER (PARTITION BY agent ORDER BY started,id) AS next_tool
    FROM tool_calls;
-- Elapsed until an observed passing rerun with byte-identical arguments,
-- not a claim that the earlier failure caused the entire interval.
CREATE VIEW verification AS
  SELECT x.id AS call,x.name,x.exit_code,x.operation_ok,
         CASE WHEN x.operation_ok=0 AND x.finished>=x.started THEN
           (SELECT min(y.finished)-x.finished FROM tool_calls y
             WHERE y.agent=x.agent AND y.name=x.name AND y.argument_key=x.argument_key
               AND y.started>=x.finished AND y.finished>=y.started
               AND y.operation_ok=1 AND y.status='succeeded' AND y.reply_ok=1) END AS recovery_seconds
    FROM tool_calls x WHERE x.name IN ('run_host_command','run_sandbox_command');
