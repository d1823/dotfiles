# ADR format

ADRs live in `docs/adr/`, numbered in sequence: `0001-slug.md`,
`0002-slug.md`. The next number is one above the highest in the folder. Create
the folder with the first ADR.

## Template

```md
# {Short title of the decision}

{One to three sentences: the context, what was decided, and why.}
```

An ADR can be a single paragraph. Its value is recording that a decision was
made and why, not filling in sections. Add these only when they carry
something:

- **Considered Options**: when the rejected alternatives are worth remembering.
- **Consequences**: when a downstream effect isn't obvious.

## When a decision changes

The code says what the application does and stays the source of truth for it;
an ADR adds why. When the code moves on from an ADR, write a new ADR for the
new decision, name the old approach under its Considered Options ("we did this,
and dropped it, because..."), and delete the old ADR. Git keeps it. Delete any
ADR that fails the bar below, too.

## The bar

All three must hold:

1. **Hard to reverse.** Changing your mind later costs something real. A
   decision that is easy to reverse just gets reversed.
2. **Surprising without context.** A reader of the code would wonder why it
   was done this way. An unsurprising decision is nobody's question.
3. **A real trade-off.** There were genuine alternatives, and one was picked
   for specific reasons. Without alternatives, an ADR only records that the
   obvious thing was done.

## What qualifies

- **Architectural shape.** "The write model is event-sourced; the read model
  is projected into MySQL."
- **Integration between contexts.** "Ordering and Billing talk through domain
  events, not synchronous HTTP."
- **Technology with lock-in.** The database, message bus, auth provider or
  deployment target. Not every library, only those that would be costly
  to replace.
- **Boundaries and scope.** "The Customer context owns customer data; other
  contexts reference it by ID only." An explicit no is worth as much as a yes.
- **Deliberate deviations from the obvious path.** "Hand-written SQL instead of
  Doctrine, because X." Anything where a reasonable reader would assume the
  opposite. These stop the next engineer from "fixing" what was deliberate.
- **Constraints the code doesn't show.** "No AWS, for compliance reasons."
  "Responses must stay within the partner API contract's latency limit."
- **Non-obvious rejections.** If GraphQL lost to REST for subtle reasons,
  record it, or someone suggests GraphQL again later.
