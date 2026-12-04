---
name: activity-plot
description: Use when investigating recorded Ende activity, choosing a useful measurement or SVG, or comparing behavior before and after a change. Covers tool use, read latency, provider retries, compaction, and usage. Not for an illustrative diagram or the live job dashboard.
---

# Answer a question from the activity archive

## Plot tool-call durations across all projects for all recorded time

Run this **once**, from the Ende checkout root, with `run_host_command`. Pass literal argv, not a shell command:

```json
{"command":{"program":"emacs","args":["-Q","--batch","-L","lisp","-l",".agents/skills/activity-plot/ende-activity-query.el","-f","ende-activity-query-batch","svg","tool-durations"]},"cwd":"."}
```

The question already specifies the population. Do not ask for a database path, CSV, dates, or scope confirmation. Each `tools.id` is one execution. The bars count **every** valid `1000 × (finished − started)` observation (ms) in six ordered duration bands, including zero and completed failures. A missing finish is unfinished; a completed row with nonnumeric, nonfinite or negative elapsed time is invalid. The chart reports both exclusions. No date filter, project join, payload read, sampling, or second query is needed.

On success, return the **complete SVG from stdout unchanged**, standalone outside a code block, with a brief finding from its labels. Ende turns it into an artifact. Never estimate marks, generate an image, or invent an artifact filename. Check `process_ok` and `stdout_truncated`: never deliver partial XML, reconstruct truncated output, or claim a plot was made if the command failed.

## Access and failure cases

- The only Ende execution permission needed is `run_host_command` allowing **host `emacs` with the applicable argv**. The skill does not grant that permission. If the tool is absent, the argv isn't permitted, or Ende reports `host command is not allowed by restrict-host-commands`, say that the plot/query cannot run because this chat does not permit the required host Emacs invocation. **Stop there.** Don't request an export, a different grant, or try another execution route. A denial happens before Emacs opens the archive.
- The skill-local `ende-activity-query.el` pins `ende-activity-query-archive` to `ende/activity.sqlite3` under the batch process's `user-emacs-directory` (the recorder default). A fresh `-Q` process does not load the user's init file or inherit a live `ende-dev-database-file` override. The helper is an ordinary batch entry point, not a registered Ende tool. It checks the private file/sidecars and v1 identity and reads a transaction including committed WAL data. Preset plots need Emacs with SQLite support.
- If Emacs runs but the archive is **missing**, report that no archive exists at the configured path. Recording is optional and off by default; disabling it does not erase existing history, and enabling it would not backfill the past. If the archive exists but has **no plottable timings**, report that and the exclusion counts, not a chart of zero activity. For an incompatible archive, unsafe permissions, unavailable dependency, or incomplete output, report the actual problem. Don't enable recording, chmod files, copy a live SQLite main file, or substitute example data.
- The archive can contain private material from other projects. Read only fields needed for the question. Keep raw prompts, replies, tool arguments, error text and attachment bytes out of chat; never evaluate archived content.

## Run a different measurement

Keep the same Emacs argv through `ende-activity-query-batch`; replace the trailing `"svg","tool-durations"` arguments. Choose the unit of observation before making the plot. A number, table, or “not recorded” can be a better answer than a chart.

| Question | Recipe | What the marks mean |
|---|---|---|
| Which tools did we call most? | `tool-calls` | One execution per `tools.id`, including unfinished calls. Zero-based bars; top six by count, ties by name. The total and number of tools shown are labeled; the data contains every group. This isn't a failure-rate ranking. |
| What happened after a provider attempt failed? | `retry-outcomes` | One **logical request** with an observed failed attempt, classified by its last attempt before the cutoff: not retried, recovered, failed after retry, or unfinished/unknown. Bars count requests, not attempts. A later successful chat is not a retry. |
| Were slow disk reads returning more text? | `read-file-latency` | One dot per completed successful `read_file` with a text result. X = UTF-8 bytes of decoded `result.content`; Y = `(finished − started) × 1000` ms. A successful partial read counts for the excerpt actually returned. |
| What about live buffers? | `read-buffer-latency` | Same axes, `read_buffer` only. Unsaved buffer content need not match disk. Keep the two populations separate. |

For these four windowed recipes pass `svg RECIPE FROM UNTIL [DIRECTORY]`, each as a separate argument. Use actual integer UTC epoch seconds in `[from, until)` and the exact recorded run directory (including its trailing slash), or omit the directory for all projects. This directory is the originating buffer's directory, not necessarily a Git root. Time membership is by tool start or (for retries) request start; finishes at or after `until` aren't yet known. The read recipes report unfinished, failed and unusable results separately. Points can overlap. Over 250 candidate reads, narrow the stated scope or aggregate the whole population; don't present the first 250 as representative.

`data` in place of `svg` returns the ordered JSON series: `[label, count]` rows or `[execution_id, content_bytes, elapsed_ms]` read rows, with scope and applicable exclusions. The SVG description fingerprints the series including its final newline. Separate live queries are not a frozen snapshot. To reproduce a saved private series with the same helper revision, use `emacs -Q --batch -L lisp -l ende-activity-plot -f ende-activity-plot-batch replay SERIES.json`. Windowed `svg` (after the directory or `-`) and `replay` accept `XMAX [YMAX]` to lock axes; clipping is rejected.

For before/after, keep the directory, unit, workload, selection and exclusions the same. State windows, denominators and fingerprints; compare on common axes. If a reader needs fewer calls, compare total time and calls for the same passage too. Don't infer causation from a scatter plot.

## Ask the archive with your own SQL

Use `sql SQL [JSON-PARAMETERS]` for **one caller-written read-only SQLite query**, including joins, CTEs and aggregates. Tables are in `main`; see [METRICS.md](METRICS.md) for keys, grains, and what isn't recorded. Pass SQL as a single literal argument. Bind `?` values with a JSON array encoded as the next argument; never interpolate them. For example, to count disk reads by run kind, the trailing argv is:

```json
["sql","SELECT r.kind, count(*) AS calls FROM tools t JOIN attempts a ON a.id=t.attempt JOIN requests q ON q.id=a.request JOIN runs r ON r.id=q.run WHERE t.name=? GROUP BY r.kind ORDER BY r.kind","[\"read_file\"]"]
```

The result is a complete JSON object with `columns` and `rows`; SQLite NULL becomes JSON null. Custom SQL uses the fixed sibling `query.py` internally (Python 3.8+ with SQLite 3.31+); **do not invoke Python or a shell as an Ende tool**. The SQLite authorizer permits ordinary archive tables and innocuous built-ins, not writes, additional attachments, caller PRAGMAs, virtual tables or extension loading. Raw BLOB results are refused. Limits: 500 rows, 32 KiB each for SQL and JSON output, a 10-second SQLite progress deadline, and a 128 MiB SQLite heap budget. Over limit means an error, not partial data; aggregate to answer a whole-population question.

For a new plot keep the query, ordered numeric series, units and exclusions together. Use deterministic rendering and check source rows against labels and geometry on a small fixture, including a zero or missing value. Use `svg-designer` for presentation, not measurement. If the field needed to answer the question wasn't recorded, say so.
