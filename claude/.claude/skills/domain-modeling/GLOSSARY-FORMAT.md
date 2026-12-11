# GLOSSARY.md format

## Structure

```md
# {Context name}

{One or two sentences: what this context is and why it exists.}

## Language

**Order**:
{One or two sentences describing the term.}
_Avoid_: Purchase, transaction

**Invoice**:
A request for payment for an **Order**, sent to its **Customer** after
delivery.
_Avoid_: Bill, payment request

**Customer**:
A person or organization that places an **Order**.
_Avoid_: Client, buyer, account
```

## Rules

- **Be opinionated.** When several words exist for one concept, pick the best
  and list the others under `_Avoid_`.
- **Keep definitions tight.** One or two sentences that say what the thing is,
  not what it does.
- **Bold other glossary terms inside a definition**, as `**Order**`, and let
  the sentence around them say how the two relate.
- **Only terms specific to this context.** General programming concepts
  (timeouts, error types, utility patterns) stay out, however much the project
  uses them.
- **Group terms under subheadings** when natural clusters emerge. A single
  cohesive area can stay a flat list.

## Several contexts

A `GLOSSARY-MAP.md` at the root lists the contexts, where each lives, and how
they relate:

```md
# Glossary map

## Contexts

- [Ordering](./src/Ordering/GLOSSARY.md): receives and tracks customer orders
- [Billing](./src/Billing/GLOSSARY.md): generates invoices and processes payments
- [Fulfillment](./src/Fulfillment/GLOSSARY.md): manages warehouse picking and shipping

## Relationships

- **Ordering → Fulfillment**: Ordering emits `OrderPlaced` events; Fulfillment
  consumes them to start picking
- **Fulfillment → Billing**: Fulfillment emits `ShipmentDispatched` events;
  Billing consumes them to generate invoices
- **Ordering ↔ Billing**: shared types for `CustomerId` and `Money`
```

Start with one `GLOSSARY.md`. Split by context only when the same word means
two different things in two parts of the repository and both meanings are
right. Count contexts, not packages: many packages can share one language.
Splitting a bloated glossary gives several bloated glossaries, so trim it
first.
