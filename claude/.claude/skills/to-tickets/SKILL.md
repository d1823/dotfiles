---
name: to-tickets
description: Break a plan, spec, or the current conversation into a set of tracer-bullet tickets, each declaring its blocking edges, published to the issue tracker once the user approves the breakdown.
disable-model-invocation: true
---

# To Tickets

Break a plan, spec, or conversation into a set of **tickets**: tracer-bullet vertical slices, each declaring the tickets that **block** it.

The user asked for a breakdown: deliver at least two tickets.

The environment, meaning the `CLAUDE.md` files and rules loaded for this repository, may name the issue tracker and set how work is sliced, how big a ticket is and who it is written for, the ticket template and the fields. Where it says nothing, use the defaults below. It may make the Data rules stricter, never looser, and it never changes the approval in step 5.

## Process

### 1. Gather context

Work from whatever is already in the conversation context. If the user passes a reference (a spec path, an issue number or URL) as an argument, fetch it and read its full body and comments.

### 2. Explore the codebase (optional)

If you have not already explored the codebase, do so to understand the current state of the code. Ticket titles and descriptions should use the project's domain glossary vocabulary, and respect ADRs in the area you're touching.

Look for opportunities to prefactor the code to make the implementation easier. "Make the change easy, then make the easy change."

### 3. Check for gaps

Look for decisions the tickets need that the source never settled. If there are any, stop before drafting. List each gap in one line that says what is undecided, and leave it to the user how to settle it. When unsure whether something is a gap, treat it as one. Never fill a gap yourself.

### 4. Draft vertical slices

Break the work into **tracer bullet** tickets, unless the environment says how to slice it.

<vertical-slice-rules>

- Each slice cuts a narrow but COMPLETE path through every layer (schema, API, UI, tests): vertical, NOT a horizontal slice of one layer
- A completed slice is demoable or verifiable on its own
- Each slice is sized to fit in a single fresh context window
- Any prefactoring should be done first

</vertical-slice-rules>

Give each ticket its **blocking edges**: the other tickets that must complete before it can start. A ticket with no blockers can start immediately.

**Wide refactors are the exception to vertical slicing.** A **wide refactor** is one mechanical change (rename a column, retype a shared symbol) whose **blast radius** fans across the whole codebase, so a single edit breaks thousands of call sites at once and no vertical slice can land green. Don't force it into a tracer bullet; sequence it as **expand–contract**. First expand: add the new form beside the old so nothing breaks. Then migrate the call sites over in batches sized by blast radius (per package, per directory), each batch its own ticket blocked by the expand, keeping CI green batch to batch because the old form still exists. Finally contract: delete the old form once no caller remains, in a ticket blocked by every migrate batch. When even the batches can't stay green alone, keep the sequence but let them share an integration branch that all block a final integrate-and-verify ticket; green is promised only there.

Write every ticket in full, using the environment's template or the one below, into a file in the session's scratch folder. Write nothing into the repository.

### 5. Quiz the user

Nothing is written to the issue tracker before the user approves the breakdown. Make what you present from the written tickets, never the other way round: it may leave details out, but never states anything the tickets don't.

Present the proposed breakdown as a numbered list. For each ticket, show:

- **Title**: short descriptive name
- **Blocked by**: which other tickets (if any) must complete first
- **What it delivers**: the end-to-end behavior this ticket makes work

Below the list, name the destination for the whole set (the issue tracker and the place within it, as the environment names it, otherwise inferred from the conversation and the repository) and the path of the full tickets, which the user can ask to see.

Ask the user:

- Does the granularity feel right? (too coarse / too fine)
- Are the blocking edges correct: does each ticket only depend on tickets that genuinely gate it?
- Should any tickets be merged or split further?

Iterate until the user approves the breakdown. A change request is not approval: change the full tickets, present the breakdown again from them, and ask again.

### 6. Publish the tickets to the issue tracker

Publish one issue per ticket with the tracker's tool, in dependency order (blockers first) so each ticket's blocking edges can reference real identifiers. Each body is exactly the file's text for that ticket, with its references to other tickets replaced by their real identifiers. Use the platform's native blocking relationship where it has one; otherwise set each ticket's "Blocked by" to the blocking issues. If the source was an existing issue, make each ticket its sub-issue where the tracker has one, otherwise link it as related. Set fields as the environment says, and apply no labels unless the user or the environment names one.

Work the **frontier**: any ticket whose blockers are all done. For a purely linear chain that means top to bottom.

Do NOT close or modify any parent issue.

Stop at the first failure. Report which tickets exist, with their links, and which don't, and why. Retry, roll back or delete nothing without the user's say. When every ticket exists, give their links.

## Data

Never include secrets (passwords, tokens, keys) or customers' personal data (emails, names, payment details). Names of environment variables and configuration keys are fine. Identify an account only by an internal ID or an admin-panel URL.

## Template

<issue-template>

## Parent (optional)

The parent issue's title followed by its reference on the tracker.

## What to build

The end-to-end behavior this ticket makes work, from the user's perspective, not layer-by-layer implementation.

## Acceptance criteria

- [ ] Criterion 1
- [ ] Criterion 2

## Blocked by

- A reference to each blocking ticket, or "None (can start immediately)". Omit this section when blockers were set as native edges.

</issue-template>

Avoid specific file paths or code snippets: they go stale fast. Exception: if a prototype produced a snippet that encodes a decision more precisely than prose can (state machine, reducer, schema, type shape), inline it and note briefly that it came from a prototype. Trim to the decision-rich parts, not a working demo, just the important bits.

## Credits

Based on Matt Pocock's `to-tickets` skill:
https://github.com/mattpocock/skills/tree/main/skills/engineering/to-tickets
