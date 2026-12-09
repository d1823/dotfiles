---
name: to-spec
description: Turn what the conversation decided into a spec that a fresh agent
  session can build from, and publish it to a ticketing system once the user
  confirms where. No interview, just synthesis of what was already settled.
disable-model-invocation: true
---

Turn what the conversation and the codebase already established into a spec.
A fresh agent session builds from it without ever seeing the conversation, so
it records every decision that was made and nothing that wasn't. Don't
interview the user: the deciding is done.

## Process

1. Explore the repository to understand the area the work touches, if you
   haven't already. When the repository has a domain glossary, use its
   vocabulary throughout the spec. When it has ADRs for the area, respect
   them. Many repositories have neither; go on without them.

2. Check for gaps: decisions the spec needs that the conversation never
   settled. If there are any, stop before writing. List each gap in one line
   that says what is undecided, and leave it to the user how to settle it.
   Never fill a gap yourself: a spec that states something the user never
   decided is a defect.

3. Sketch the seams at which the feature will be tested. Prefer existing seams
   to new ones, and use the highest seam possible. If new seams are needed,
   propose them at the highest point you can. The fewer seams across the
   codebase, the better; the ideal number is one. Check with the user that
   these seams match their expectations before writing.

4. Write the spec using the template below. Keep it in the conversation; write
   no file.

5. Publish it as described under Publishing.

## Publishing

Propose where the spec goes: a ticketing system and the place within it,
inferred from the conversation and the repository. The user confirms it or
names another; nothing is published before that.

- If a skill exists for creating tickets in that system, get the destination
  confirmed, then hand off to that skill. The spec is the ticket's body, in
  place of that skill's own rules for the body. Its approval covers the spec
  and the ticket's fields together; don't ask for a separate approval of the
  spec.
- Otherwise show the whole spec together with the destination and every field
  you will set, and create the ticket with the system's tool only on a clear
  go-ahead to that draft. A change request is not approval: apply it, show the
  whole draft again and ask again. After creating, give the ticket's link.

Apply no labels unless the user names one.

## Data

Never include secrets (passwords, tokens, keys) or customers' personal data
(emails, names, payment details). Names of environment variables and
configuration keys are fine. Identify an account only by an internal ID or an
admin-panel URL.

## Template

<spec-template>

## Problem Statement

The problem that the user is facing, from the user's perspective.

## Solution

The solution to the problem, from the user's perspective.

## User Stories

A LONG, numbered list of user stories. Each user story should be in the format
of:

1. As an <actor>, I want a <feature>, so that <benefit>

<user-story-example>
1. As a mobile bank customer, I want to see balance on my accounts, so that I
   can make better informed decisions about my spending
</user-story-example>

This list of user stories should be extremely extensive and cover all aspects
of the feature.

## Implementation Decisions

A list of implementation decisions that were made. This can include:

- The modules that will be built/modified
- The interfaces of those modules that will be modified
- Technical clarifications from the developer
- Architectural decisions
- Schema changes
- API contracts
- Specific interactions

Do NOT include specific file paths or code snippets. They may end up being
outdated very quickly.

Exception: if a prototype produced a snippet that encodes a decision more
precisely than prose can (state machine, reducer, schema, type shape), inline
it within the relevant decision and note briefly that it came from a
prototype. Trim it to the decision-rich parts, not a working demo, just the
important bits.

## Testing Decisions

A list of testing decisions that were made. Include:

- A description of what makes a good test (only test external behavior, not
  implementation details)
- Which modules will be tested
- Prior art for the tests (i.e. similar types of tests in the codebase)

## Out of Scope

A description of the things that are out of scope for this spec.

## Further Notes

Any further notes about the feature.

</spec-template>

## Credits

Based on Matt Pocock's `to-spec` skill:
https://github.com/mattpocock/skills/tree/main/skills/engineering/to-spec
