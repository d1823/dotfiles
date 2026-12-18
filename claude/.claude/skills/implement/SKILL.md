---
name: implement
description: "Implement a piece of work based on a spec or set of tickets."
disable-model-invocation: true
---

Implement the work described by the user in the spec or tickets.

The environment, meaning the `CLAUDE.md` files and rules loaded for this repository, may name the issue tracker. Where it says nothing, the reference's shape and the tools available show which one it is.

If the user passes a ticket reference, fetch it (full body and comments, and its spec, if any) from the issue tracker and state its title before starting. If the reference is ambiguous, or matches no ticket, ask.

Record `HEAD` as the **starting point** before writing any code.

Call the Skill tool with "tdd" where possible, at pre-agreed seams.

Run typechecking regularly, single test files regularly, and the full test suite once at the end, unless the change touches nothing the suite reads (code, tests or their config).

You're done when every acceptance criterion of the ticket, or every requirement of the spec, has a passing test or a stated reason it can't have one, and the full suite is green or, for a change it doesn't read, skipped with that reason stated.

Once done, commit your work to the current branch. When the work comes from tickets, keep the tracker and the history in step: every commit names the tickets it works on, and the one that completes a ticket says so. Where you know the tracker's closing keyword (such as `Closes #12`), use it, so the ticket closes as its work lands; a ticket only partly covered stays open.

Then call the Skill tool with "code-review" to review the work, with the starting point as the fixed point. Commit any fixes on top. A finding you judge wrong stays unfixed and goes in your report, with the reason.

## Credits

Based on Matt Pocock's `implement` skill:
https://github.com/mattpocock/skills/tree/main/skills/engineering/implement
