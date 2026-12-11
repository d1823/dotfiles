# Design it twice

When the user wants to explore alternative interfaces for a deepening
candidate, have parallel subagents design it in radically different ways. The
first idea is rarely the best (Ousterhout, "Design it twice"). Uses the
vocabulary in [SKILL.md](SKILL.md).

## 1. Frame the problem

Before starting the subagents, explain the problem to the user:

- the constraints any new interface has to satisfy
- the dependencies it would rely on, and their categories from
  [DEEPENING.md](DEEPENING.md)
- a rough code sketch that makes the constraints concrete; an illustration,
  not a proposal

Show it, then go straight on to the subagents. The user reads while they work.

## 2. Start the subagents

Start at least three subagents in parallel, each with a fresh context, and
each told to produce a radically different interface. Give each a technical
brief of its own, separate from the explanation for the user: file paths,
coupling details, the dependency category, and what sits behind the seam.
Include the vocabulary from [SKILL.md](SKILL.md) and from the project's
`GLOSSARY.md`, so every design names things the same way.

Give each a different constraint:

- Minimize the interface: one to three entry points, the most leverage per
  entry point.
- Maximize flexibility: support many use cases and extension.
- Optimize for the most common caller: make the default case trivial.
- Where dependencies cross the seam: design around ports and adapters.

Each subagent returns:

1. the interface: types, methods and parameters, plus invariants, ordering and
   error modes
2. an example of a caller using it
3. what the implementation hides behind the seam
4. the dependency strategy and its adapters
5. the trade-offs: where leverage is high and where it's thin

## 3. Compare

Present the designs one at a time, then compare them in prose by **depth**,
**locality** and **seam placement**. End with the design you think is
strongest and why; when parts of several would combine well, propose the
combination. Be opinionated: the user wants a strong read, not a menu.
