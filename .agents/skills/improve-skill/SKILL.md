---
name: improve-skill
description: Use when the user asks to create or revise a project skill and the intended behavior is clear. For a skill idea or proposed fix still under discussion, use explore-feature.
---

# Create or revise a skill

If the need or approach is open, work it out with the user using `explore-feature`; stay read-only. Once the user asks for the agreed edit, make it without another sign-off.

## Make the edit

For each skill you're creating or changing, choose a realistic user question that would reveal the intended behavior. Add a boundary case when useful, such as a similar request that should still go elsewhere. Before editing, preserve the actual starting catalog and relevant skill bodies, including any uncommitted wording.

Use `.agents/skills/<name>/SKILL.md` with `name` and `description` frontmatter. Write the description for someone choosing from the catalog and the body for someone who has already chosen the skill. Refer to existing workflows instead of copying them. Leave unrelated work alone; don't push unless asked.

For wording alone, inspect the diff and check that the skill can be discovered and read. Don't default to a full code suite or code scorecard. If you change a script, a command the skill actually runs, or how the loader or another component uses it, exercise that executable part separately. Use `implement-plan` for code work where appropriate. Do the reply comparison in either case.

## Compare replies

Run each question in two independent, fresh contexts. For a revised skill, compare its actual prior text with its revision. For a new skill, compare the same current skills without it and with it. Hold all other skills fixed between the two runs.

Give both contexts the exact same question, relevant conversation history, fixtures and constraints. Don't give either an expected answer, the editor's rationale or the other reply. To test selection, provide each side's catalog and let it choose a skill or none, with the corresponding bodies available to read; don't preselect the target. To test behavior after selection, supply the instructions that apply on each side.

Ask each context for the reply it would send the user, not a critique of the skill. Use read-only fixtures. Label proposed tool actions “simulated, not executed”; don't change real state, run a nested workflow or report simulated work as completed.

In chat, show the exact question and both replies verbatim, labeled **Before** and **After**. Point to what changed and why it matters for this request: a different skill selected, a question asked instead of an edit, or needless work avoided. Say if the result was unchanged or worse. If a run wasn't possible, identify it and say why; don't invent a reply or claim success.
