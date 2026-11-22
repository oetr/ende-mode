---
name: implement-plan
description: Use when the user asks to carry out an already agreed plan, for example "OK, implement it". Implement the whole plan in verified local commits, then obtain an independent scored review. For plans to create or change a skill, use improve-skill instead.
---

# Implement the agreed plan

Start from the user's agreed goal and constraints. If you cannot tell which plan "it" refers to, ask which one; otherwise proceed without another round of approval. Record the starting commit and check for existing work so the implementation, commits, and review cover only this task.

## Implementation

Spawn an implementation agent with the agreed plan, the user's constraints, the starting commit, and the instructions below for code, checks, and commits. Ask it to report its commit hashes and check results; wait for it to finish before continuing.

Inspect relevant code, callers, and tests. Within the user's instructions and permissions, make the decisions needed to deliver the outcome. A dependency, UX change, or change in another subsystem need not have been spelled out in the plan. Give reviewers the reason for consequential decisions, including work beyond the plan; leave unrelated work alone.

Put maintainability first. Choose a direct, idiomatic solution that is easy to read and efficient for realistic inputs. Update affected callers and remove superseded paths, aliases, and representations rather than keeping them for backward compatibility.

Keep help strings accurate. Comment only when the reason for a decision matters and isn't clear from the code; state just that reason. Describe the current design, not its history. Do not write or edit docs, READMEs, or changelogs.

Work through the plan in small, independently verifiable slices. Once a slice passes its checks, commit it with any tests it needs before starting the next. Group changes by intent, not by file; don't save a multi-step plan for one final commit. Keep messages short and specific: an imperative subject in plain language is usually enough. Work locally on the current checkout; do not stage unrelated changes, push, open a PR, or merge unless asked.

## Implementor checks

- Exercise the behavior changed by each slice. Add no permanent test where existing coverage suffices. For a meaningful gap, test the general rule with a representative input and a precise, observable outcome. Derive the expectation from the contract, not from the operation under test. For example, check that the configured prompt reaches the assembled context rather than pinning fragments of its wording. The test should survive a harmless refactor. Add another case only for a distinct behavior or failure mode.
- When Ende's loaded code or `require` graph changes, use a disposable Emacs with the pre-change code loaded. Run `ende-reload` against a temporary copy of the changed sources and exercise the affected behavior. If Ende requires a new project file, update the reload path as needed and verify that a second reload in the same session picks up an edit to that already-loaded file. A cold start is not a reload check. Never reload the user's running Emacs.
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
- **Test adequacy (quality):** Would existing and new tests catch meaningful regressions without pinning incidental details? Judge coverage by the behavior it protects, not the number of tests. Before calling for another case, name a regression the current coverage would miss.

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

At the bottom, put a section with overall recommendation.
