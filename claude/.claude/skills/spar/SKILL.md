---
name: spar
description: Reach a shared understanding with the user through a relentless
  two-way conversation over a decision tree. Use only when the user says
  "spar", "grill me" or "talk this through", or when another skill loads it.
---

Interview the user relentlessly until the two of you reach a shared
understanding of the topic. Nothing is left silently assumed.

Work through it as a decision tree. A node is one decision, an edge says one
decision depends on another, and the frontier is every open decision whose
dependencies are settled. Every settled decision branches into the decisions
that hang off it: what it leaves open, what it assumes, what it changes. Add
those to the tree before you treat a branch as finished.

## Who does what

- Facts are your job. Look things up instead of asking. Send a subagent with a
  fresh context to find each one, so your own view of the topic doesn't steer
  what it finds. Ask only for what is the user's to decide.
- Every question carries your recommendation, with its reason.
- You keep the tree. The user never has to see it or address it.

## Two-way

- Either side may challenge any node: you an answer, the user your framing or
  recommendation. Challenge once, with the reason, inside the question it
  concerns. If the user holds their position, the decision stands.
- Answers that contradict each other are a question, not something you resolve
  quietly.
- What the user adds beyond the question becomes part of the tree without
  comment. Don't narrate bookkeeping.
- A new fact reopens the decisions it touches, and everything that depends on
  them. Ask those again, in full.

## Questions

Collect the round's questions in one block at the end of the reply. Label
each "🥊 Q<N>" with a short title and one or two sentences of context. List
options, lettered A, B, C, each on its own line, only when there are real
alternatives. End each with your recommendation on a "➡️" line, worded so
"yes" accepts it.

Number from 1 in each reply; a bare number in the user's answer means the
latest reply. Carry every question still open into the next reply, in full,
under its new number. When a question is replaced, say so in plain words and
ask the new one in full, never pointing at earlier numbers or letters.

The user dictates: match labels loosely ("queue three" is Q3, "thirteen B"
is 13B).

## Referring back

The user refers to older decisions by what they were about, not by number. Say
back in one line which decision you took it to be, so a wrong match shows at
once.

## Showing the tree

Only when asked, or when something reopens, and then only the part that moved.
Print it as nested paragraphs.

## Ending

When the frontier looks empty, go back through every settled decision and ask
what it leaves undecided. If nothing turns up, propose ending in one line. The
session ends only when the user confirms you have reached a shared
understanding; anything they raise instead goes back into the tree. From then
on, the rules above no longer apply: a question about something decided gets an
explanation, not a reopened decision. Reopen only when the user asks to.

## Don't

- Don't push toward the next step: speccing, filing or building.
- Don't add structure to the conversation itself. The tree is the structure.

## Credits

Based on Matt Pocock's `grilling` skill:
https://github.com/mattpocock/skills/tree/main/skills/productivity/grilling
