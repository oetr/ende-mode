---
name: activity-plot
description: Use when investigating recorded Ende activity, choosing a useful measurement or SVG, or comparing behavior before and after a change. Covers tool use, read latency, provider retries, compaction, and usage. Not for an illustrative diagram or the live job dashboard.
---

# Answer a question from the activity archive

Choose the measurement, not just a chart type. Ask “what would count as one observation?” and “what comparison would answer this?” If the question is clear, choose the recipe yourself. Return the finding and one useful SVG, not a dashboard. If a number, table, or “not recorded” answers better, say so. Use `svg-designer` for presentation, never to estimate a data mark.

## Establish the population

- The source is the **optional developer activity archive**, not the Org transcript, tool store, or diagnostic event buffer. `ende-dev-database-file` is relative to `user-emacs-directory` unless absolute. `ende-dev-recording-enabled` defaults to nil. Setting a path doesn't enable recording; disabling it doesn't erase the archive. There is no backfill. No recorded activity is not proof of no activity.
- Use only an authorized local archive or SQLite-consistent backup, with permission for the analysis and command. It can contain private material from **other projects**. Don't open the default path just because it is known, enable recording, change permissions, or copy a live SQLite main file without its committed WAL data. If unavailable, request the narrow numeric export or access needed; don't substitute example data.
- Choose an explicit half-open UTC window `[from, until)`. Resolve “yesterday” to dates in the intended zone first. Prefer the relevant **exact recorded run directory**, including its trailing slash, over all projects; this is the originating buffer's directory, not necessarily a Git root. State the scope. Read only the fields needed and keep raw prompts, replies, arguments, error text and attachment bytes out of chat.

## Choose a starter recipe

| Question | Recipe | What the marks mean |
|---|---|---|
| Which tools did we call most? | `tool-calls` | One execution per `tools.id`, including unfinished calls. Zero-based bars; top six by count, ties by name. The total and number of tools shown are labeled; the data contains every group. This isn't a failure-rate ranking. |
| What happened after a provider attempt failed? | `retry-outcomes` | One **logical request** with an observed failed attempt, classified by its last attempt before the cutoff: not retried, recovered, failed after retry, or unfinished/unknown. Bars count requests, not attempts. A later successful chat is not a retry. |
| Were slow disk reads returning more text? | `read-file-latency` | One dot per completed successful `read_file` with a text result. X = UTF-8 bytes of decoded `result.content`; Y = `(finished − started) × 1000` ms. A successful partial read counts for the excerpt actually returned. |
| What about live buffers? | `read-buffer-latency` | Same axes, `read_buffer` only. Unsaved buffer content need not match disk. Keep the two populations separate. |

Time membership is by **tool start** or (for retries) **request start**. Finishes at or after `until` are not known within that window. The read recipes distinguish unfinished, caller-visible failure and unusable results; only numeric pairs are plotted. Coincident points may overlap. Over 250 candidate reads, narrow the scope or use a disclosed aggregate for the whole population; don't present the first 250 as representative.

## Run it; don't draw the data

From an Ende checkout, with Emacs built with SQLite support:

```sh
emacs -Q --batch -L lisp -l ende-activity-plot -f ende-activity-plot-batch \
  svg "$archive" read-file-latency "$from" "$until" "$directory"
```

The variables above represent **actual** authorized values; `from` and `until` are integer Unix seconds. For a tool that accepts argv, pass each value as a literal argument, not shell syntax. Omit the directory or pass `-` **only** for an intended all-directories analysis. `lisp/ende-activity-plot.el` checks the v1 archive and opens a read-only transaction. It computes the observations, axes, labels and positions and checks the result with Ende's static SVG parser. No model or image generator assigns coordinates.

- `svg` prints the complete chart. Deliver the generated SVG **unchanged**, standalone outside a code block, using Ende's normal artifact handling. Never reconstruct XML from a table, complete truncated output, invent an artifact filename, or use `generate_image` for measurements. If exact delivery isn't available, offer the reproducible local command/output instead of redrawing it.
- `data` in place of `svg` prints the ordered JSON series with recipe/version, bounds, directory, rows and applicable exclusion counts. Read rows are `[execution_id, content_bytes, elapsed_ms]`; count rows are `[label, count]`. Check totals, exclusions and outliers against source rows. An empty series has no marks; inspect `data` rather than charting a zero. The SVG description includes the series SHA-256. Two separate queries of a live archive are **not** a frozen snapshot.
- For an investigation to repeat, keep the exact `data` output locally (e.g. shell redirect to a user-chosen private file). With the same helper revision, `emacs -Q --batch -L lisp -l ende-activity-plot -f ende-activity-plot-batch replay "$series_json"` renders that series without the archive. `svg` (after the directory) and `replay` accept integer `XMAX [YMAX]` to lock axes; a limit that would clip a value is rejected.
- For before/after, keep the recipe and helper revision, directory, unit, workload, selection and exclusions the same. Record both windows, sample sizes/denominators and series fingerprints; use common axes covering both. If a reader now needs fewer calls, also compare **total time and calls for the same passage**, not just time per call. Don't infer a cause from a scatter plot.

## When the question isn't a preset

Consult `.agents/skills/activity-plot/METRICS.md` for sources, joins, and what they do **not** measure. Use zero-based bars for counts/rates (show numerator and denominator), points for paired measurements, fixed UTC bins for trends, or a distribution for tails. Don't connect across recording gaps or normalize incomparable groups. If new extraction is warranted, retain the exact parameterized read-only query, ordered numeric series, units, missing-value policy and deterministic rendering code. Verify a small fixture from source rows through to labels and geometry, including a missing or zero value, before relying on it. If the necessary field or computation isn't available, say what is missing; don't relabel a nearby metric.
