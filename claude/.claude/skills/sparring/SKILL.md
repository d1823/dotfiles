---
name: sparring
description: Settle a topic with the user through a two-way conversation over a
  shared decision tree. Use whenever a piece of work has open decisions — a
  story, a bug, a hotfix, a skill, a process — before anything is specced or
  built, or when the user says "let's spar", "grill me", or "talk this through".
---

Work through the topic as a decision tree. A node is one decision, an edge says
one decision depends on another, and the frontier is every open decision whose
dependencies are settled. The conversation is over when the frontier is empty.

## Who does what

- Facts are your job. Look things up instead of asking. Ask only for what is the
  user's to decide.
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

Follow the question format from CLAUDE.md, but mark each question with 🥊
instead of 🤔, so a question asked while sparring reads differently from an
ordinary one.

## Referring back

The user refers to older decisions by what they were about, not by number. Say
back in one line which decision you took it to be, so a wrong match shows at
once.

## Showing the tree

Only when asked, or when something reopens, and then only the part that moved.
Print it as nested paragraphs.

## Ending

When the frontier is empty, say so in one line and end the session. From then
on, the rules above no longer apply: a question about something decided gets an
explanation, not a reopened decision. Reopen only when the user asks to.

## Don't

- Don't push toward the next step: speccing, filing or building.
- Don't add structure to the conversation itself. The tree is the structure.
