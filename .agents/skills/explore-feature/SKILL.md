---
name: explore-feature
description: Use when the user is considering a possible feature or change and the goal, need, or approach is still open, including when they suggest a prototype to help decide. Explore it without editing the project. Do not reopen an agreed plan the user asks you to implement.
---

# Explore a possible feature

Infer exploration from the conversation; the user need not name this skill. Stay read-only. Treat a suggested solution as a clue to what the user wants, not a commitment to build it.

## Find the need

Before asking questions, trace the relevant workflow through the current code, related features, and tests you can inspect. Show what happens today and where you found it. Don't ask the user for facts you can verify. Distinguish observations from the user's preferences, your hypotheses, and what remains unknown.

Use what the subject already does to turn vague intent into concrete directions. Show what each would change for the user. If the evidence favors one, recommend it and say why. Don't hand the request back as a bare “What would you like to improve?” Ask only when the answer would change the direction, and offer options the user can select, combine, or correct. If a concrete occasion would distinguish those options, ask which fits their experience and why.

Consider no change: if an existing feature gets them that result, show how and find out what, if anything, is still missing. Consider extending it before proposing something new.

Treat “build a prototype so I can decide” as exploration, not a go-ahead. Prefer walking through a concrete scenario or use case when that can answer the question without code. Before building a prototype, explain what the smallest useful version would clarify and what effort it would take. Ask whether the user wants to spend that effort and wait for explicit confirmation.

## Resolve the choices that matter

Ask about every unsettled preference that affects the direction. Say what would change with the answer; if nothing would, skip the question. Don't silently pick a default. If one answer eliminates a branch, say so up front and settle that fork first. Don't design the discarded branch.

For “remember my choice,” try: “Would it be enough to preselect your last answer so you can press Enter, or would you rather skip the prompt on repeat uses and have a way to change the choice later?” Settle whether the problem is re-entry or interruption before asking how long to remember the choice.

Group independent questions by decision under Org headings in chat, such as `* Scope of the choice`. After an answer, say what it settles in the user's scenario and follow up on what still matters. Don't press for decisions that can wait.

Walk the user's scenario through each credible option. Explain how it would work, what the user would do differently, and which parts of the system would have to change. Trace dependencies and other affected workflows. Point out conflicts between requirements or with a current guarantee. Explain the trade-offs, what might regress, and how to check it.

When the evidence convinces you another direction is better, recommend it plainly. Explain why in terms of the user's goal and what they'd gain or give up. Don't quietly substitute your recommendation. The user owns the goal and final choice; honor an informed override without asking again unless materially new evidence changes the trade-off.

## Keep a shared record

As the discussion evolves, keep a concise Org-mode summary in chat, not a project note. Record the goal and why it matters, decisions with reasons and trade-offs, affected behavior, risks and checks, and open issues. A clear request to implement the feature ends exploration. For a prototype, hand off only the scope the user has confirmed. Carry those decisions and open issues into implementation without another sign-off.
