---
name: implement-plan
description: Use when the user asks to carry out an already agreed plan, for example "OK, implement it". For plans to create or change a skill, use improve-skill instead.
---

# Implement the agreed plan

Start from the user's agreed goal and constraints. If you cannot tell which plan "it" refers to, ask which one. Record the starting commit and check for existing work so only this task is committed.

Run Emacs only in batch mode (`emacs --batch`), including for manual checks, UI tests, reloads, and delegated work. Never start or use a graphical Emacs. If a check requires a GUI, report it as not run and explain why.

## Resolve open questions

Before editing, check the plan, the user's prior answers, and the relevant code, callers, and tests. Follow established conventions for routine implementation details. If anything remains underspecified, ask the user: name the choice and what the options would change. Group known questions and wait for the answers. If everything is settled, proceed without another sign-off.

## Implementation

Give the implementation agent the plan, the user's answers and constraints, the starting commit, and these instructions. If it discovers an unresolved choice while implementing, it must pause before making the affected change and return the question and its last verified checkpoint to you. Ask the user, wait for their answer, then pass it back to the implementer to resume. Don't guess a default or silently expand scope.

Before each meaningful slice, identify what should change and what callers rely on staying the same, including implicit guarantees. Revisit those assumptions if the solution changes shared code, who owns state, or where or when work runs. Prefer the design that needs fewer new assumptions. Check unfamiliar runtime guarantees against documentation or source; a successful experiment alone cannot establish one.

Put maintainability first. Choose a direct, idiomatic solution that is easy to read and efficient for realistic inputs. Update affected callers and remove superseded paths, aliases, and representations rather than keeping them for backward compatibility.

Keep help strings accurate. Comment only when the reason for a decision matters and isn't clear from the code; state just that reason. Describe the current design, not its history. Do not write or edit docs, READMEs, or changelogs.

Work through the plan in small, independently verifiable slices. Once a slice passes its checks, commit it with any tests it needs before starting the next. Group changes by intent, not by file; don't save a multi-step plan for one final commit. Keep messages short and specific: an imperative subject in plain language is usually enough. Work locally on the current checkout; do not stage unrelated changes, push, open a PR, or merge unless asked.


## Implementor checks

- Match verification effort to risk, not diff size. What could this solution break even if the requested behavior works and the suite passes? Pick a plausible, consequential regression and identify the check that would catch it. Reuse existing coverage where it suffices; don't invent extra work for trivial changes.
- For a shared mechanism, exercise another affected caller beyond the motivating case. For asynchronous changes, consider what else can run while an operation waits. Force the risky ordering where practical, confirm it occurred, and use bounded waits. Follow the effect through to the consumer: a callback can run while work it schedules never happens. Check the relevant completion, failure or cancellation path for correct execution context, exactly-once delivery and cleanup.
- Exercise the behavior changed by each slice. Add no permanent test where existing coverage suffices. For a meaningful gap, test the general rule with a representative input and a precise, observable outcome. Derive the expectation from the contract, not from the operation under test. For example, check that the configured prompt reaches the assembled context rather than pinning fragments of its wording. The test should survive a harmless refactor. Add another case only for a distinct behavior or failure mode.
- Use disposable checks when permanent tests are prohibited. Before committing, inspect the actual diff against the intended change and preserved guarantees. Resolve material findings and repeat affected checks. Report significant gaps rather than treating an unverified assumption as established.
- When Ende's loaded code or `require` graph changes, load the pre-change code in a disposable `emacs --batch` process. Run `ende-reload` against a temporary copy of the changed sources and exercise the affected behavior. If Ende requires a new project file, update the reload path as needed and verify that a second reload in the same session picks up an edit to that already-loaded file. A cold start is not a reload check. Never reload the user's running Emacs.
- Run the full suite at the end (`make check` in Ende). Keep the actual results of focused checks, the full run, and the reload check for the report. Distinguish a failed check from one not run; neither is a pass.
- Provide proof and measurable evidence artifacts that you have actually done the work.
- Make sure to not break token cache, prove that it's not broken.


## Final response

Finish with the implementer's results. In a short Org-mode reply, say what changed, list the local task commits (short hash and purpose), and report what each check exercised and whether it passed, failed, or wasn't run. Note any unfinished work and why. Stop there; do not start a separate review or produce a scorecard.
