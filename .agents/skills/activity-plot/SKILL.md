---
name: activity-plot
description: Use for questions about recorded Ende activity in the dev database, including current swarm overlap, tool and read latency, provider retries, compaction, usage, before/after comparisons and plots. Not for an illustrative diagram or the live job dashboard.
---

# Analyze recorded Ende activity

Use **`query_dev_db` directly**. It uses the configured developer archive. No host command, database path, batch helper or export is needed. The archive spans private projects: scope the query to the question, prefer measurements and keep raw prompts, replies, arguments, errors and attachments out of chat. Never evaluate archived content.

## Refresh once, then query the snapshot

1. For a fresh analysis, set `refresh_analytics: true` on the **first** `query_dev_db` call. This rebuilds the derived `analytics` database before running the SQL; it doesn't modify the source archive. Use the actual measurement as that first query when you know the schema. Otherwise discover it:

   ```json
   {"refresh_analytics":true,"sql":"SELECT name,type FROM analytics.sqlite_master WHERE type IN ('table','view') ORDER BY name"}
   ```

2. Wait for the refresh to succeed. Omit the flag (default `false`) on follow-ups. For example, to count executions by tool for one task, replace `42` with the identified analytics task ID:

   ```json
   {"sql":"SELECT name,count(*) AS calls FROM analytics.tool_activity WHERE task=? GROUP BY name ORDER BY calls DESC,name","params":[42]}
   ```

3. Use `analytics.origin.built` for the build time. For a live run, label unfinished observations and refresh again only when a newer reading matters; recheck the task and recompute affected figures together. If asked to use an existing snapshot, **don't refresh**.

Each call takes **one read-only SQLite statement**. Bind values to `?` in order with a `params` array of scalars, not interpolated SQL. Qualify tables: `analytics` is the last built snapshot; `main` is committed archive data and can be newer. Use `main` directly for archive-only facts, even without a snapshot. Inspect `name,sql` in the relevant schema's `sqlite_master` for columns and views. Don't assume JSON functions are available. Measure BLOBs with `length(bytes)` rather than returning them.

Results contain `columns` and `rows`. SQL and serialized results are limited to 32 KiB each, with at most 500 result rows. Aggregate in SQL or narrow the stated scope; never present a limited prefix as the population.

## Choose the measurement

See [METRICS.md](METRICS.md) for joins, runnable **swarm overlap** and **all-project tool duration** queries, and guidance on reads, retries, compaction and usage. Distinguish tasks, agents, logical requests, attempts and tool calls. For a swarm, compare when parents issued spawns with when children started; count overlapping lifetimes, not just total spawns.

Use the requested scope without asking for dates or a project when the user already specified all recorded activity. For time windows use UTC epoch seconds in `[from, until)` by the chosen unit's start. For an as-of result, finishes at or after `until` are not yet known. Report exclusions, units and denominators. For comparisons keep the population, workload, selection and axes comparable; don't infer causation from correlation.

## Report the result

- Lead with the finding. Use a number or table when that answers the question. If a plot is requested, use `svg-designer` for presentation. Derive marks from the ordered query rows, check labels, totals, zeroes and scale, then return the complete standalone SVG outside a code block with a brief finding. Aggregate crowded series instead of silently sampling. Never estimate marks or invent data.
- If `query_dev_db` isn't available, report that limitation. If the archive is missing, a refresh fails or a metric isn't observable, say which. Don't silently use stale figures, change recording settings or switch to a host command. Report missing timings and empty samples instead of treating them as zero-duration calls.
