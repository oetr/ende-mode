---
name: close-implementation
description: Use when asked to take an agreed code change through independent acceptance or take over a repeated review/fix loop. For implementation alone use implement. Not for a standalone review, an investigation, or editing skills.
---

# Close an implementation

Own the handoffs and the acceptance decision. Start at the first unfinished step. Don't make the user relay reports, approve routine fixes, or launch another review. Respect their scope, permissions and verification limits throughout, including in delegated work.

## Establish what counts as done

Recover the agreed plan, decisions, previous findings, implementation report and check results from the conversation, available history and task commits. Check the actual working tree. Record the last reviewed revision, the candidate revision and any uncommitted changes separately. Preserve unrelated work. If there is no previous review, use the task's starting revision as the base.

Before editing, give each requirement a stable ID. State the observable result, guarantees to preserve, important boundaries, required proof and non-goals. Keep production behavior, evaluator correctness and research results separate. A fixture passing isn't evidence of real-world performance. Don't add or drop a requirement to get a verdict. Pause for the user only on unresolved choices that change scope, behavior or acceptable risk.

Keep one compact record, not a new list per pass:

- Task: base, candidate, decisions, current phase and which review, correction and recheck have already happened.
- Requirement: ID, behavior, required proof and actual result.
- Finding: ID, requirement, triggering case, expected vs actual, evidence, disposition and reason, fix revision and verification result.

Carry the record through handoffs, compaction and the final reply. Reuse an authorized task record if one exists; otherwise keep it in chat and put relevant IDs and proof references in normal task commit bodies. On resumption, recover and reconcile it with the current revision. Never infer a pass from missing history or reset the pass count because the agent changed.

## Implement the rule, not the example

For code work, read and follow the project's `implement` skill. Its stop after the implementation report applies to the implementer. You coordinate acceptance separately. If a candidate already exists, don't implement it again.

Before a fix, identify the violated rule, the assumption that failed and which callers, representations and boundary conditions share it. Check the important interactions, not just each condition alone. For example, a correction must score the same in one passage as in overlapping pages delivered out of order. Derive a check from that rule. Keep implementation commits small and verified, but assess the whole rule together.

## One independent acceptance review

Count an existing independent review covering this candidate and contract. Otherwise delegate one read-only review to a fresh reviewer who did not implement the change. Supply the contract, record, constraints, base and candidate, changed paths, implementation report and actual check results. Ask them to verify the evidence against the code, trace affected callers and challenge the riskiest interactions. Review the delta since the last reviewed revision plus unresolved obligations, not the entire roadmap again. Don't delegate another review loop.

Require a disposition for each requirement and prior finding. A clean review is valid. Triage new findings before acting:

- **Blocker:** a demonstrated contract violation or material regression. Require the scenario, expected and actual behavior, and a reproducible check or concrete code path. Reopen an existing ID only with new evidence against that same guarantee.
- **Missing proof:** identify the required check and obtain it if permitted. Missing required proof prevents acceptance; it isn't automatically a code defect.
- **Decision:** isolate a genuine policy or scope conflict for the user rather than guessing.
- **Follow-up:** separate optional hardening, new metrics and other improvements. Don't turn them into repairs without approval.

## One correction, one targeted recheck, then stop

If the review passes, stop. Otherwise group confirmed blockers by violated rule and use one correction pass, with the same implementation checks. Give an independent reviewer the previous verdict, updated record, exact repair delta and verification evidence. Recheck the blockers, affected guarantees and regressions from that delta only. Reuse unaffected evidence. Verify the candidate still matches what was reviewed.

If the same rule still fails, explain the failed design assumption and what needs to change. Don't try another example patch or restart the audit. If a blocker remains, required proof is missing, the candidate changed underneath the review, or independent review is unavailable, stop **not accepted**. Self-review is not independent verification.

Lead with **accepted** only when every required outcome has evidence for the candidate, independent review is complete and no blockers remain. Otherwise lead with **not accepted** and the precise reason. Give the revision, compact record, checks and remaining decision or next step. Keep optional follow-ups separate. Don't ask whether to run another review.
