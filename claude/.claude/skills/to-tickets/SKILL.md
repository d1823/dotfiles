---
name: to-tickets
description: Split a spec or the current conversation into tickets, each
  declaring the tickets that block it, and publish them to a ticketing system
  once the user approves a summary of them.
disable-model-invocation: true
---

Split the work into **tickets**, each declaring the tickets that **block** it.
The user asked for a split: deliver at least two tickets.

The environment, meaning the `CLAUDE.md` files and rules loaded for this
repository, may set how work is sliced, how big a ticket is and who it is
written for, the ticket template, the fields and the ticketing system. Where it
says nothing, use the defaults below. It may make the Data rules stricter,
never looser, and it never changes the Approval step.

## Process

1. Gather context from the conversation. If the user passes a reference (a spec
   path, an issue number or URL), fetch it and read its full body and comments.

2. Explore the repository to understand the area the work touches, if you
   haven't already. When the repository has a domain glossary, use its
   vocabulary in ticket titles and descriptions. When it has ADRs for the area,
   respect them. Many repositories have neither; go on without them. Look for
   opportunities to prefactor the code to make the implementation easier: "Make
   the change easy, then make the easy change."

3. Check for gaps: decisions the tickets need that the source never settled. If
   there are any, stop before writing. List each gap in one line that says what
   is undecided, and leave it to the user how to settle it. When unsure
   whether something is a gap, treat it as one. Never fill a gap yourself.

4. Slice the work, as the environment says or by the default below. Give each
   ticket its blocking edges: the other tickets that must complete before it
   can start. A ticket with no blockers can start immediately.

5. Write every ticket in full, using the environment's template or the default
   below, into a file in the session's scratch folder. Write nothing into the
   repository.

6. Get approval, then publish, as described below.

## Default slicing

Break the work into **tracer bullet** tickets.

<vertical-slice-rules>

- Each slice cuts a narrow but COMPLETE path through every layer (schema, API,
  UI, tests): vertical, NOT a horizontal slice of one layer
- A completed slice is demoable or verifiable on its own
- Each slice is sized to fit in a single fresh context window
- Any prefactoring should be done first

</vertical-slice-rules>

**Wide refactors are the exception to vertical slicing.** A **wide refactor**
is one mechanical change (rename a column, retype a shared symbol) whose
**blast radius** fans across the whole codebase, so a single edit breaks
thousands of call sites at once and no vertical slice can land green. Don't
force it into a tracer bullet; sequence it as **expand–contract**. First
expand: add the new form beside the old so nothing breaks. Then migrate the
call sites over in batches sized by blast radius (per package, per directory),
each batch its own ticket blocked by the expand, keeping CI green batch to
batch because the old form still exists. Finally contract: delete the old form
once no caller remains, in a ticket blocked by every migrate batch. When even
the batches can't stay green alone, keep the sequence but let them share an
integration branch that all block a final integrate-and-verify ticket; green is
promised only there.

## Approval

Nothing is written to a ticketing system before the user's go-ahead to a
summary. Make the summary from the written tickets, never the other way round:
it may leave details out, but never states anything the tickets don't. Show:

- a numbered list in dependency order, blockers first: each ticket's title,
  the tickets that block it, and a summary of what it delivers
- the destination for the whole set: the ticketing system and the place within
  it, as the environment names it, otherwise inferred from the conversation and
  the repository
- the path of the full tickets, which the user can ask to see

A change request is not approval: change the full tickets, make the summary
again from them, show it and ask again.

## Publishing

On the go-ahead, create one ticket per entry with the system's tool, in
dependency order (blockers first) so each ticket's blocking edges can reference
real identifiers. Each body is exactly the file's text for that ticket, with
its references to other tickets replaced by their real identifiers.

- Use the system's native blocking relationship where it has one; otherwise
  fill in each ticket's "Blocked by" section.
- If the source was a published spec or issue, link each ticket to it: with the
  system's native parent link where one fits, otherwise with a "relates to"
  link. Do NOT close or modify the parent.
- Set fields as the environment says, and apply no labels unless the user or
  the environment names one.

Stop at the first failure. Report which tickets exist, with their links, and
which don't, and why. Retry, roll back or delete nothing without the user's
say. When every ticket exists, give their links.

## Data

Never include secrets (passwords, tokens, keys) or customers' personal data
(emails, names, payment details). Names of environment variables and
configuration keys are fine. Identify an account only by an internal ID or an
admin-panel URL.

## Default template

<issue-template>

## Parent (optional)

The parent issue's title followed by its reference on the tracker.

## What to build

The end-to-end behavior this ticket makes work, from the user's perspective,
not layer-by-layer implementation.

## Acceptance criteria

- [ ] Criterion 1
- [ ] Criterion 2

## Blocked by

- A reference to each blocking ticket, or "None (can start immediately)". Omit
  this section when blockers were set as native edges.

</issue-template>

Avoid specific file paths or code snippets: they go stale fast. Exception: if a
prototype produced a snippet that encodes a decision more precisely than prose
can (state machine, reducer, schema, type shape), inline it and note briefly
that it came from a prototype. Trim to the decision-rich parts, not a working
demo, just the important bits.

## Credits

Based on Matt Pocock's `to-tickets` skill:
https://github.com/mattpocock/skills/tree/main/skills/engineering/to-tickets
