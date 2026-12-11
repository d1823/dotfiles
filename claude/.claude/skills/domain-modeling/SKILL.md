---
name: domain-modeling
description: Build and sharpen a project's domain model, its terms in
  GLOSSARY.md and its hard decisions in ADRs. Use when discussing a codebase's
  terminology, writing or editing GLOSSARY.md, or recording or editing an ADR.
---

Build and sharpen the project's domain model while a design is being
discussed: challenge terms, test relationships against concrete scenarios, and
write terms and decisions down the moment they settle. This skill is for
changing the model. Reading `GLOSSARY.md` for its vocabulary needs no skill;
any task can do that.

## Where the files live

Most repositories have a single
[bounded context](https://martinfowler.com/bliki/BoundedContext.html):

```
/
├── GLOSSARY.md
├── docs/
│   └── adr/
│       ├── 0001-event-sourced-orders.md
│       └── 0002-mysql-for-write-model.md
└── src/
```

A `GLOSSARY-MAP.md` at the root means the repository has several contexts. The
map says where each one lives. Each context has its own `GLOSSARY.md` and
`docs/adr/`; the root `docs/adr/` holds the decisions that span the system:

```
/
├── GLOSSARY-MAP.md
├── docs/
│   └── adr/
└── src/
    ├── Ordering/
    │   ├── GLOSSARY.md
    │   └── docs/adr/
    └── Billing/
        ├── GLOSSARY.md
        └── docs/adr/
```

With several contexts, work out which one the topic belongs to, and ask when
it isn't clear.

Create files lazily: `GLOSSARY.md` with the first settled term, `docs/adr/`
with the first ADR. Create nothing in advance.

## During the conversation

- **A term clashes with the glossary.** Say so at once: the glossary defines
  "cancellation" as X, but the user seems to mean Y.
- **A term is vague or overloaded.** Propose one precise canonical term: does
  "account" mean the Customer or the User? Those are different things.
- **Relationships are under discussion.** Invent concrete scenarios that probe
  the edges, until the boundaries between concepts are exact.
- **The user says how something works.** Check the code. When it disagrees,
  quote it back: the code cancels whole Orders, but partial cancellation was
  just called possible.

Each of these is a question for the user, asked in the format the conversation
already uses.

## The glossary

Write a term into `GLOSSARY.md` the moment the user settles it, not in a batch
at the end. Follow [GLOSSARY-FORMAT.md](GLOSSARY-FORMAT.md).

`GLOSSARY.md` is a glossary and nothing else: no implementation details, no
spec, no decisions, no scratch notes. The most common failure is treating it as
a place to store every answer the user gives. When an entry grows past its
definition, trim it back; the file should get shorter as often as it gets
longer.

## ADRs

Offer an ADR only for a decision that is hard to reverse, would surprise a
reader who doesn't know its context, and came out of a real trade-off between
alternatives. When one of the three is missing, offer none, and say which one
failed. Most conversations produce no ADR. Write one only once the user accepts
it, following [ADR-FORMAT.md](ADR-FORMAT.md).

## Don't

- Don't write a term the user hasn't settled. A glossary the agent filled in
  unreviewed is worse than none: later sessions treat its guesses as true.
- Don't invent vocabulary for the user. Precision comes from their
  understanding; this skill holds them to it.

## Credits

Based on Matt Pocock's `domain-modeling` skill:
https://github.com/mattpocock/skills/tree/main/skills/engineering/domain-modeling
