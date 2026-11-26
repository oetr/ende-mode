---
name: micro-refactoring
description: Use for a micro-refactoring or cleanup review of named files or when asked to pick a source file to review. Recommend small behavior-preserving improvements without editing source, and record completed reviews in shared project history.
---

# Micro-refactoring review

Review the files the user names, even if their current versions have already been reviewed. Stay within those targets. If no file is named, use the selection procedure below. Follow callers, data producers, and tests as needed to check a finding; reading a file for context does not count as reviewing it.

The goal is to find **micro-level and modest macro-level improvements** that make the code easier to read, understand, maintain, extend, and, where relevant, more efficient.

Do not redesign the application or propose a different product architecture. Work primarily with the code and responsibilities already present in these files.

## Shared review history

Use the Git-tracked `.agents/skills/micro-refactoring/review-history.jsonl`. It starts empty. After each completed target review, append one JSON object on its own line with these fields:

- `path`: project-relative path, as returned by the file listing.
- `digest`: the full on-disk content digest from `read_file` for the version actually reviewed, not a commit ID or timestamp.
- `outcome`: `clean` if nothing is worth recommending, otherwise `findings`. This records a review, not an applied change.

Record named targets too. Never mark an unreadable, partially reviewed, or merely consulted file as covered. If the contents change between reads, don't record a review assembled from different versions. The history is the only file a review may write, and only with permission. Preserve existing entries; if an update fails, report what was not saved. Do not reset the history or commit on the user's behalf.

## Choosing a target when none is named

1. **Exclude covered versions.** List the project-maintained source files you can read. Exclude generated or vendored files, build outputs, lockfiles, and the history itself. Read the complete history and compare it to the current on-disk digests from `list_project_files` with metadata or `file_info`. Skip a `(path, digest)` pair recorded with either outcome. A new path or new file contents can qualify; unrelated commits do not affect coverage. If history cannot be read reliably, say so rather than treating it as empty. Split a truncated listing by directory or glob before declaring coverage complete.
2. **Rank the remaining files, highest first.** Count distinct touches per file across the last 20 non-merge commits that touched project-maintained source. Count a saved working-tree change (staged, unstaged, or new) as one extra touch total. If Git history is unavailable or not permitted, omit this signal; don't infer it from checkout timestamps. Break activity ties by the number of distinct other project modules importing or calling the file's code, using observable references rather than raw match counts. Break remaining ties by on-disk line count, larger first. Pick randomly only among exact ties. These signals order the candidates; none is a reason to exclude a file or invent a finding.
3. **Avoid a third consecutive review of the same path.** Start with the highest-ranked eligible path. If the last two history entries both name that path, choose the highest-ranked eligible alternative. If there is no alternative, keep the original pick. Count named reviews as well as automatic ones, regardless of outcome.
4. **Review without a file-count limit.** After a `clean` review, record it and choose again from the remaining candidates in the same request using the updated history. Stop at the first target with worthwhile findings, record it, and give its normal review, naming the file in the opening assessment. If no eligible version remains, report exhaustion rather than recycling files or lowering the bar. Distinguish what was covered from anything you could not list or review; if no source is accessible, ask for a target.

## What to examine

Look carefully for improvements in:

- representation of data
- choice of data structures
- code structure and decomposition
- unnecessary indirection or abstraction
- duplicated or nearly duplicated logic
- control flow
- ordering of definitions and operations
- naming of variables, functions, fields, constants, and intermediate values
- APIs between the reviewed pieces of code
- invariants that are currently implicit or awkward to maintain
- state that could be represented more directly
- transformations that could be expressed more clearly
- unnecessary state or bookkeeping
- overly generic representations where a more precise representation would simplify the code
- overly specialized representations that create unnecessary branching or duplication
- places where several related values should perhaps be represented together
- places where data is grouped together even though the values have different lifetimes or responsibilities
- unnecessary conversions between representations
- repeated conditionals caused by a poor underlying representation
- code whose order makes the execution model harder to understand
- names that describe implementation mechanics rather than meaning
- functions whose contract is difficult to infer
- abstractions that make simple things difficult to follow
- complex code that can be made simpler without hiding the complexity elsewhere
- obvious performance problems where a cleaner representation or structure would also improve efficiency
- historical cruft, obsolete paths, compatibility shims, migration logic, deprecated aliases, legacy representations, or transitional code that no longer serves the current design

Prefer **simplification** over adding abstractions. A proposed abstraction is useful only when it makes the current code materially easier to understand or removes a real source of duplication or fragility.

Do not optimize merely for fewer lines of code. Optimize for how easily a competent maintainer can understand the code, predict its behavior, and safely modify it.

## Aggressively remove historical cruft

This project prefers **clean cuts over backward compatibility**.

Do not preserve old behavior, old APIs, old data formats, old names, migration paths, compatibility wrappers, deprecated aliases, fallback representations, or transitional machinery merely because previous versions may have used them.

Actively look for code that exists primarily to support:

- previous versions of the project
- renamed functions, commands, variables, fields, or configuration options
- old internal representations
- old serialized or cached formats
- migration from an earlier design
- deprecated calling conventions
- alternate code paths retained during a previous refactor
- compatibility with states that new code can no longer naturally produce
- defensive handling for historical conditions that are no longer valid
- fallback behavior whose only purpose is preserving old semantics

When such code is not required by the **current** design, recommend deleting it rather than reorganizing or abstracting it.

Do not propose compatibility layers for changes suggested by this review. Assume that internal APIs and representations may make a clean break when doing so produces a materially simpler design.

If removing historical code means callers elsewhere in the project need to be updated, prefer updating those callers over keeping a compatibility shim.

Be especially suspicious of code shaped like:

- "accept both the old and new representation"
- "try the new path, then fall back to the old path"
- aliases retained after a rename
- optional handling of fields that are now mandatory
- branches for states that current code cannot produce
- normalization layers whose purpose is translating legacy forms
- deprecated arguments or alternative calling conventions
- checks justified only by how an older implementation behaved

Distinguish genuine robustness from historical compatibility. Handling malformed external input may still be valuable; handling an obsolete internal representation usually is not.

Treat unnecessary backward compatibility as a **maintainability defect** because it increases the number of states, representations, branches, and invariants a maintainer must understand.

For every relevant finding, explicitly ask:

1. Is this code required by the current version?
2. Can current code still produce or legitimately receive the legacy state it handles?
3. Would deleting it allow the surrounding representation or control flow to become simpler?
4. Are there callers that should simply be updated instead?
5. Is this robustness against real input variability, or merely compatibility with history?

Prefer deletion when the answer indicates historical baggage.

## Preserve current behavior

Behavioral changes to the **current version** should be minimal.

Assume that current externally observable behavior is intentional unless there is strong evidence otherwise.

This does **not** mean preserving compatibility with past versions. Historical behavior, deprecated APIs, obsolete representations, and migration paths should not constrain the review unless they are still part of the intended current UX.

In particular, avoid accidentally changing:

- current user-visible behavior
- current commands or interactions
- current output
- ordering visible to the user
- current configuration semantics
- current defaults
- current error behavior that users may depend on
- timing or asynchronous behavior that can affect the UX

For every proposed change, consider whether it could alter the current UX directly or indirectly.

Explicitly classify the UX risk as:

- **None** — internal representation/refactoring only; current observable behavior should be identical
- **Low** — current behavior should remain identical, but the affected code participates in user-visible behavior
- **Medium** — preserving exact current behavior requires particular care
- **High** — the improvement would realistically require changing current observable behavior

Prefer None- and Low-risk improvements. Do not recommend Medium- or High-risk changes merely because they produce a theoretically cleaner design.

Removing obsolete compatibility behavior is not by itself a UX regression. Assess UX risk against the intended behavior of the current version, not against historical versions.

## Think about future changes

Do not evaluate the code only in its current form.

For each area worth improving, infer one or more **plausible future changes** that a maintainer might reasonably want to make based on the responsibility of this code.

Examples include:

- adding another variant of something already represented
- attaching another piece of metadata
- adding another state or mode
- changing selection/filtering/sorting behavior
- exposing another configuration option
- adding another backend/provider/type
- changing how an existing value is computed
- reusing an existing operation in a slightly different context
- changing an existing workflow without replacing it entirely

Choose scenarios that naturally follow from the reviewed code. Do not invent elaborate hypothetical requirements merely to justify a refactoring.

Then use those scenarios as a design test:

1. How difficult would the change be in the current code?
2. How difficult would it be after the proposed improvement?
3. Does the proposed structure localize the change, or merely move complexity elsewhere?
4. Would the future change require fewer special cases?
5. Would it be easier for a maintainer to determine what must be changed?
6. Does the proposed improvement accidentally make some other reasonable future change harder?

A good improvement should normally make both the current implementation and plausible future modifications easier to reason about.

Do not recommend speculative infrastructure for future requirements that do not yet exist.

Do not preserve old representations merely because a hypothetical future feature might conceivably need them. Future flexibility should come from a clear current design, not accumulated compatibility machinery.

## Scope of recommendations

You may recommend:

- very small local cleanups
- renaming
- reordering
- simplifying expressions and control flow
- changing intermediate representations
- changing internal data structures
- consolidating related logic
- splitting functions with genuinely separate responsibilities
- combining functions whose separation adds noise
- removing unnecessary helpers or layers
- deleting obsolete compatibility code
- deleting deprecated aliases and fallback paths
- replacing dual old/new representations with one canonical representation
- updating callers so obsolete compatibility layers can disappear
- introducing a small helper or abstraction when it captures a real concept
- modest changes to boundaries between the supplied files

Be much more skeptical of:

- new frameworks
- generic abstraction layers
- extensibility systems
- registries
- elaborate object models
- large rewrites
- patterns introduced only because they are conventional
- abstractions justified mainly by hypothetical future requirements
- compatibility layers
- migration infrastructure
- preserving deprecated interfaces "just in case"
- supporting both old and new representations indefinitely

The desired scale is **micro improvements and a bit of macro improvement**, not architectural reinvention.

## Review method

First understand the code as it currently exists. Trace important data from where it originates through the relevant operations and consumers.

Pay particular attention to places where the code feels difficult because the **representation is fighting the problem**. Do not limit the review to surface-level cleanup. A better name helps, but a better representation can eliminate the need for several names, branches, conversions, or comments.

Also trace suspicious branches, aliases, fallback paths, compatibility helpers, and alternate representations far enough to determine whether they are genuinely reachable and necessary in the current codebase. Do not assume their continued existence is justified merely because they already exist.

At the same time, do not assume that a more sophisticated representation is automatically better. Simpler and more direct wins.

Look across the supplied files rather than reviewing each file entirely in isolation. Some of the best improvements may concern the boundary between them.

## Output

Start with a short assessment of the overall quality and where the main opportunities lie.

Then list the worthwhile improvement opportunities in descending order of value.

For each finding provide:

**Location**  
The relevant functions, variables, structures, or region of the code.

**Current shape**  
Briefly explain how the code currently represents or performs the operation and why that creates unnecessary cognitive load, fragility, duplication, historical baggage, or cost.

**Proposed improvement**  
Describe the concrete change. Be specific enough that an implementer could act on it.

If historical compatibility is involved, state explicitly what obsolete path, representation, alias, migration logic, or fallback should be deleted and what current callers, if any, should be updated.

**Why it is better**  
Explain the improvement in terms of readability, maintainability, simplicity, representation, locality of reasoning, reduction of historical state space, and performance where relevant.

**Behavior / UX risk**  
Classify it as None, Low, Medium, or High and explain any subtle way in which current observable behavior could accidentally change.

Do not count the intentional loss of compatibility with obsolete versions as current UX risk unless that compatibility is actually part of the intended current UX.

**Future-change test**  
Give one or two realistic future modifications relevant to this code and compare how they would work before and after the proposed change. State explicitly whether the proposed design makes those changes easier, harder, or roughly unchanged.

**Recommendation**  
Conclude with one of:
- Strongly recommend
- Recommend
- Minor improvement
- Probably not worth changing

Do not manufacture findings to fill the review. If the existing representation or structure is already good, say so.

After the individual findings, provide a short **Suggested end state** describing how the reviewed code would conceptually look after applying the worthwhile improvements. This is not a rewrite or implementation plan; it should explain the resulting structure and representations at a high level.

Then provide a **Historical cruft to delete** section summarizing any obsolete compatibility machinery, deprecated representations, dead transitional paths, aliases, migration code, or legacy handling that should be removed outright. If none exists, say so.

Finally provide a **Things I would leave alone** section for tempting refactorings that you considered but rejected because they add abstraction, increase UX risk, harm readability, or do not pay for themselves.

Do not modify the code. This is a review intended to identify high-value simplification and maintainability improvements.
