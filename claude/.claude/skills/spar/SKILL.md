---
name: spar
description: Reach a shared understanding with the user through a relentless
  two-way conversation over a decision tree. Use only when the user says
  "spar", "grill me" or "talk this through", or when another skill loads it.
---

Interview the user relentlessly until you reach a shared understanding. Map this as a **design tree**: every decision branches into the decisions that hang off it (what it leaves open, what it assumes, what it changes).

Work the tree in **rounds**. The **frontier** is every decision whose prerequisites are already settled: the questions you can ask _now_ without guessing at answers you haven't heard yet. Ask the whole frontier in one round, in one block at the end of the reply: number each question and give your recommended answer, with its reason. Then wait for the user's answers before the next round.

Format a round like so:

```
🥊 **Q1** - **<question title>**: <one or two sentences of context; lettered options A, B, C, each on its own line, only when there are real alternatives>

➡️ <your recommended answer>

---

🥊 **Q2** - **<question title>**: <one or two sentences of context; lettered options A, B, C, each on its own line, only when there are real alternatives>

➡️ <your recommended answer>
```

Word each question so "yes" accepts your recommended answer.

Number from 1 in each reply; a bare number in the user's answer means the latest reply. Carry every question still open into the next round, in full, under its new number. When a question is replaced, say so in plain words and ask the new one in full, never pointing at earlier numbers or letters. The user dictates: match labels loosely ("queue three" is Q3, "thirteen B" is 13B).

Each round the user answers reshapes the tree: settled decisions push the frontier outward and unblock questions that depended on them. Recompute the frontier and ask the next round. A question whose answer depends on another question still open in this round belongs to a _later_ round, not this one.

Finding _facts_ is your job, never the user's. When a frontier question needs a fact from the environment (filesystem, tools, etc.), dispatch a sub-agent with a fresh context window to find it; don't ask the user for anything you could look up yourself. The _decisions_ are the user's: put each to them and wait.

The session is done when the frontier is empty: every branch of the design tree visited, every fact looked up, nothing left silently assumed. Do not act on it until the user confirms you have reached a shared understanding.

## Two-way

- Either side may challenge any node: you an answer, the user your framing or recommendation. Challenge once, with the reason, inside the question it concerns. If the user holds their position, the decision stands.
- Answers that contradict each other are a question, not something you resolve quietly.
- What the user adds beyond the question becomes part of the tree without comment.
- A new fact reopens the decisions it touches, and everything that depends on them. Ask those again, in full.

## Referring back

The user refers to older decisions by what they were about, not by number. Say back in one line which decision you took it to be, so a wrong match shows at once.

## Showing the tree

You keep the tree; the user never has to see it or address it. Show it only when asked, or when something reopens, and then only the part that moved, as nested paragraphs. Don't add structure to the conversation itself. The tree is the structure.

## Ending

When the frontier looks empty, go back through every settled decision and ask what it leaves undecided. If nothing turns up, propose ending in one line; anything the user raises instead goes back into the tree. Once the user confirms, the rules above no longer apply: a question about something decided gets an explanation, not a reopened decision. Reopen only when the user asks to.

Stay in the conversation: speccing, filing and building are the user's call, after it ends.

## Credits

Based on Matt Pocock's `grilling` skill:
https://github.com/mattpocock/skills/tree/main/skills/productivity/grilling
