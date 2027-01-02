# Measuring recorded Ende activity

Use `query_dev_db` as described in [SKILL.md](SKILL.md). The projection is defined in `lisp/ende-analytics.sql` and `lisp/ende-analytics.el`. Inspect the attached schema for the available columns.

## Choose the row to count

| Unit | Analytics source | What it means |
|---|---|---|
| Session / task | `analytics.sessions`, `analytics.tasks` | A session groups related tasks; a task is a root run with its descendants, not a swarm board item. Missing conversation IDs don't establish a shared session. |
| Agent | `analytics.agents` | Includes Main (`parent IS NULL`). `task` points to the root, `parent` to the direct caller. `role` can be unknown. |
| Logical request | `analytics.requests` | One ordinal within `agent`. Separate `work`, `title` and `compact`. Join `config` to `analytics.configurations.id` for the requested model, transport and effort. |
| Provider attempt | `analytics.attempts` | One try within `request`. `sent` is the first recorded local send, not remote receipt. `sent-started` includes preparation and any other pre-send delay; it doesn't isolate a cause. |
| Tool execution | `analytics.tool_calls` | One `id` per execution, including repeated calls. `analytics.tool_activity` adds task, session, project, role, request, model, phase and `duration_ms`. |

Use integer IDs **within one snapshot**. To look up facts not projected, join `agents.run → main.runs.id`, `requests.request → main.requests.id`, `attempts.attempt → main.attempts.id` or `tool_calls.execution → main.tools.id`. Don't equate analytics IDs with archive rowids, provider call IDs or displayed job numbers. `main.runs.job` identifies the displayed job; check time and scope too. `main.runs.directory` is the originating directory, not necessarily `tasks.project`.

## Swarm overlap

For a current swarm, look for a recent task with children and the expected roles, not just the newest chat (which may be this investigation). Bind the chosen **task ID** to `?`:

```sql
SELECT g.id, g.parent, g.role, x.attempt AS spawn_batch,
       x.started-t.started AS spawn_s, g.started-t.started AS start_s,
       g.finished-t.started AS end_s,
       (SELECT min(q.started) FROM analytics.requests q WHERE q.agent=g.id)
         - x.started AS spawn_to_request_s
FROM analytics.agents g JOIN analytics.tasks t ON t.id=g.task
LEFT JOIN analytics.tool_calls x ON x.agent=g.parent AND x.execution=g.parent_call
WHERE g.task=? ORDER BY g.started,g.id
```

Compare launches by parent and attempt, then child starts and first requests. Check `spawn_agent` calls without a matching child separately. Staggered calls aren't evidence of a scheduler queue. For concurrency, sweep start (+1) and finish (−1) events, combining ties. Count agents alive in each interval, weighting by interval length. Label any cutoff used for open runs. Agent lifetimes include waiting; compare `[sent, finished)` for attempts in flight, not CPU use. Don't add overlapping wall times.

## All-project tool durations

Count every execution once, including completed failures. For all recorded time, use this query without a project join, payloads, sampling or a date filter:

```sql
WITH timings AS (
  SELECT started,finished,1000.0*(finished-started) AS ms FROM analytics.tool_calls
)
SELECT CASE WHEN finished IS NULL THEN 'unfinished'
            WHEN typeof(started) NOT IN ('integer','real')
              OR typeof(finished) NOT IN ('integer','real')
              OR ms IS NULL OR ms NOT BETWEEN 0 AND 1.7976931348623157e308 THEN 'invalid'
            WHEN ms=0 THEN '0' WHEN ms<100 THEN '1' WHEN ms<1000 THEN '2'
            WHEN ms<10000 THEN '3' WHEN ms<60000 THEN '4' ELSE '5' END AS band,
       count(*) AS calls
FROM timings GROUP BY band ORDER BY band
```

Bands 0–5 in ms: **0**, **(0,100)**, **[100,1000)**, **[1000,10000)**, **[10000,60000)**, **≥60000**. Fill absent bands with zero. Report unfinished and invalid separately; if no valid timings remain, say so instead of plotting an empty distribution.

## Other measurements

- **Tool volume and reliability:** Count calls by name, including unfinished ones. For a top-six chart sort by count descending, then name, and show the total. For caller-visible failure use `reply_ok=0` over known replies; report unknowns and unfinished calls separately. Recorder `status` and command `operation_ok` / `exit_code` answer different questions. `analytics.errors` classifies failures by source and category. `analytics.verification.recovery_seconds` measures time to a passing rerun with identical arguments in the same agent, not time necessarily caused by the failure.
- **Read latency:** Separate `read_file` from `read_buffer`. Pair valid `duration_ms` with `result_bytes` for successful replies only when measuring **whole reply size**, including JSON escaping and metadata. That's not UTF-8 bytes of decoded `result.content`, source file size or bytes scanned. If exact content size can't be obtained safely, say so; label any proxy explicitly. A successful partial read isn't a failure. Count failed, unfinished and unusable observations separately.
- **Retries:** Group `analytics.attempts` by `request`, not by agent. Among logical requests with an observed failed attempt, classify by the last attempt started before the cutoff: not retried, recovered, failed after retry, or unfinished/unknown. A later successful request isn't a recovery.
- **Traffic:** Count `main.events` with `kind='send'` once per `seq`, joining `payload` to `main.blobs.hash` for `length(bytes)`. Count repeated sends, not distinct hashes. A missing size is unknown. Don't multiply a shared submission by its members. Logical and prepared bodies aren't proof of transmission. `analytics.deliveries` only identifies unambiguous exact text results observed in a later send.
- **Compaction:** `analytics.compactions` counts requests, not triggers or applied fences. Separate manual `agents.kind='chat-compact'` from automatic chat/agent requests. For rates, count affected agents over *all* eligible agents. Compare input and next-work message counts only where a next work request exists.
- **Files and skills:** Join `analytics.file_access.call` to `tool_calls.id`; a patch can have several paths. Check the reply before counting modifications. A mentioned path, catalog entry or `analytics.tool_availability` row doesn't prove a write, skill selection or permission. Instructions may be supplied without a `read_file` call.
- **Usage:** Join `analytics.usage.attempt` to `attempts.id` without multiplying by tool calls. Keep reported model, input, output and cache counts separate from requested settings. Report missing usage, not zero. Prices aren't recorded; label estimates and cite dated rates and applicable cache/batch rules.
