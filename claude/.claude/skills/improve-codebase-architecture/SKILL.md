---
name: improve-codebase-architecture
description: Scan a codebase for deepening opportunities, present them as a
  visual HTML report, then spar through whichever one the user picks.
disable-model-invocation: true
---

Find where the codebase's architecture causes friction, and propose
**deepening opportunities**: refactors that turn shallow modules into deep
ones. The aim is code that is easy to test and easy for an agent to navigate.

Call the Skill tool for "codebase-design" before anything else. Use its
vocabulary exactly in every candidate (**module**, **interface**, **depth**,
**seam**, **adapter**, **leverage**, **locality**), and never drift into
"component", "service", "API" or "boundary". The project's `GLOSSARY.md`
names the domain, and good seams take their names from it. Its ADRs in
`docs/adr/` record decisions this skill doesn't reopen lightly.

## 1. Explore

Decide where to look before looking. Deepening pays off by making future
changes easier, so weight the parts of the codebase that change most.

- When the user names a direction (a module, a subsystem, a pain point), take
  it.
- Otherwise, walk back a good stretch of `git log` to find the hot spots, the
  files and areas that keep coming up, and look there first. When the changes
  are scattered with no hot spot, widen the net.

Read `GLOSSARY.md` and the ADRs for the area first. Then send a subagent with a
fresh context to walk the code. It explores freely, without a checklist, and
notes where it meets friction:

- understanding one concept means bouncing between many small modules
- a module is shallow: its interface is nearly as complex as its
  implementation
- pure functions were extracted only for testing, while the real bugs hide in
  how they're called (no locality)
- tightly coupled modules leak across their seams
- code is untested, or hard to test through its current interface

Apply the deletion test from `codebase-design` to anything that looks shallow:
does deleting it concentrate complexity, or only move it? "Concentrates" is
the signal.

## 2. Report the candidates

Write a self-contained HTML report into the session's scratch folder, named
`architecture-review-<timestamp>.html`, so nothing lands in the repository.
Open it (`open` on macOS, `xdg-open` on Linux) and give its absolute path.
Follow [HTML-REPORT.md](HTML-REPORT.md).

Each candidate gets a card with:

- **Files**: the files and modules involved.
- **Problem**: why the current architecture causes friction.
- **Solution**: in plain words, what would change.
- **Benefits**: in terms of locality and leverage, and how the tests improve.
- **Before and after**: diagrams side by side, showing the shallowness and the
  deepening.
- **Strength**: `Strong`, `Worth exploring` or `Speculative`.

End with the top recommendation: the candidate to tackle first, and why.

Name the domain with `GLOSSARY.md`'s terms and the architecture with
`codebase-design`'s. If the glossary defines "Order", write "the Order intake
module", not "the OrderHandler" and not "the Order service".

When a candidate contradicts an ADR, list it only when the friction is real
enough to reopen the decision, and mark it on the card: "contradicts ADR-0007,
but worth reopening because...". Leave out the theoretical refactors an ADR
rules out.

Propose no interfaces yet. Ask the user which candidate to explore.

## 3. Spar

Once the user picks a candidate, call the Skill tool for "spar" and
"domain-modeling", and spar through it: the constraints, the dependencies, the
shape of the deepened module, what sits behind the seam, which tests survive.
Write to the docs as decisions settle:

- A deepened module named after a concept missing from `GLOSSARY.md` adds the
  term.
- A fuzzy term sharpened along the way updates `GLOSSARY.md` there and then.
- When the user rejects the candidate for a reason a later review would need,
  to avoid suggesting it again, offer to record it as an ADR. Skip passing
  reasons ("not worth it right now") and self-evident ones.
- When the user wants to explore alternative interfaces for the deepened
  module, follow `codebase-design`'s design-it-twice.

## Credits

Based on Matt Pocock's `improve-codebase-architecture` skill:
https://github.com/mattpocock/skills/tree/main/skills/engineering/improve-codebase-architecture
