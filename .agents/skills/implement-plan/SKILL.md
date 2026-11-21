---
name: implement-plan
description: Use when the user asks to carry out an already agreed plan, for example "OK, implement it". Implement the whole plan in verified local commits, then obtain an independent scored review. For plans to create or change a skill, use improve-skill instead.
---

# Implement the agreed plan

Start from the user's agreed goal and constraints. If you cannot tell which plan "it" refers to, ask which one; otherwise proceed without another round of approval. Record the starting commit and check for existing work so the implementation, commits, and review cover only this task.

## Implementation

Spawn an agent to implement user request, and wait until it's done before continuing.
Inspect relevant code, callers, and tests. Within the user's instructions and permissions, make the decisions needed to deliver the outcome. A dependency, UX change, or change in another subsystem need not have been spelled out in the plan. Give reviewers the reason for consequential decisions, including work beyond the plan; leave unrelated work alone.

Favor maintainability above all: use idiomatic, readable code with reasonable cost. Elegance means a direct solution rather than a convoluted one. Update current callers instead of keeping obsolete paths, aliases, or representations for compatibility's sake. Keep help strings accurate; comment only where a non-obvious reason matters. Do not write or edit docs, READMEs, or changelogs unless explicitly asked. Explain the current design, not its history.

Work through the whole plan in independently verifiable slices. Check each slice before committing it, with its tests alongside it. A plan will usually yield several small, meaningful commits, not one final dump or one commit per file. Use short, human-readable imperative subjects. Work locally on the current checkout; do not stage unrelated changes, push, open a PR, or merge unless asked.

## Implementor checks

- Exercise the behavior changed by each slice. Keep permanent tests few and purposeful: a clear setup, an observable contract, and a meaningful edge case when warranted. The test should survive an incidental implementation change and fail on the regression it claims to catch. Don't derive the expected result with the operation under test. For example, a context test can look for the configured prompt in the actual assembled context instead of pinning fragments of its wording. Add no test if existing coverage already catches the regression.
- When Ende's reload behavior can be affected, especially by new modules or changed `require` edges, use a disposable Emacs with the pre-change code loaded. Run `ende-reload` against the changed sources and exercise the affected behavior. A cold start of the new code is not this check. Never reload the user's running Emacs.
- Run the full suite at the end (`make check` in Ende). Keep the actual results of focused checks, the full run, and the reload check for the report. Distinguish a failed check from one not run; neither is a pass.

## Independent review

After implementation and verification, spawn read-only reviewers for the task's commits. Judge the count by lines added and deleted in the final task diff. For roughly a hundred changed lines one reviewer can cover both assignments; a multi-thousand-line change across many commits usually warrants two. These are guides, not thresholds. When using two, request both together and let the user's scheduler handle concurrency.

Give each reviewer a self-contained brief: the original goal, constraints and intentional changes, repository root, starting and final commits, relevant paths, check results and limits, and its assigned metrics and scales below. Ask it to inspect the diff and relevant callers or tests, not just the implementor's account. Request scores only for its assigned metrics and any High/Medium/Low findings with evidence. Review is read-only: neither the reviewers nor the implementor fix findings as part of this review. If independent review cannot be obtained, identify the missing review; don't substitute invented scores.

### Behavior and impact reviewer

- **Correctness (quality):** Does the implementation deliver the agreed behavior, including relevant failures and edge cases?
- **Blast radius (impact):** How broadly are callers, subsystems, or users affected?
- **UX changes (impact):** What changes for the user in interactions, defaults, output, or errors?
- **Side effects (impact):** What else changes in state, I/O, resource lifetime, or other operations?
- **Sensitive areas (impact):** Identify direct or indirect effects on security, skills, permissions, prompts, or other trust boundaries. Say what actually changes there.

### Code and tests reviewer

- **Readability (quality):** Can a maintainer follow the names, data, and control flow?
- **Maintainability (quality):** How easily can the current design be changed safely?
- **Elegance (quality):** Is the solution direct, without needless special cases or machinery?
- **Efficiency (quality):** Is the cost reasonable for realistic inputs? Distinguish measured cost from inference.
- **Test adequacy (quality):** Would existing and new tests catch meaningful regressions without pinning incidental details?

Score every assigned metric from 1 to 5 and explain the score with evidence. For quality, 1 is deficient, 3 adequate, and 5 strong. For impact, 1 means none and 5 far-reaching: rate the extent, not whether the change is good. A requested UX change can have high impact without being a finding. Do not average quality and impact into an overall grade.

Judge findings against the user's original goal. Report concrete defects, omissions, or unintended harmful consequences, not requested behavior or matters of taste. For each, identify the scenario, the evidence (file/symbol, commit, or check), and why the consequence matters. Put intended effects in the metric explanations. Do not manufacture findings.

## Final response

Merge the reviews into one concise Org-mode reply, not a file or separate reviewer transcripts. Use real, foldable headings, in this order:

1. `* Findings` — deduplicate findings and rank them High, Medium, Low, highest first. State the severity, evidence, and consequence of each. If none were found, say so.
2. `* Commits` — a short list, one short hash and apt description per task commit.
3. `* Implementor checks` — a list, one item per check. Say what was exercised and how, then give the result: passed, failed (what happened), or not run (why).
4. `* Scorecard` — one Org subheading per metric, quality metrics first, then impact metrics. Put the explanation and evidence beneath each heading so they fold away. Preserve material disagreements rather than implying consensus.

Pad names with spaces to the width of the longest metric name. Reserve one column for `↓` (impact only; blank for quality), then a space, so all `N/5` scores align. Use no parentheses. Quality headings end at the score. Only impact headings append ` - <extent> impact`, using `no`, `limited`, `moderate`, `broad`, or `far-reaching` for scores 1 through 5 respectively.

```org
** Correctness       4/5
** Maintainability   5/5
** Blast radius    ↓ 2/5 - limited impact
** UX changes      ↓ 3/5 - moderate impact
```
