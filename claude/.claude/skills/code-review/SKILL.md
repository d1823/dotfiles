---
name: code-review
description: Review the changes since a fixed point (a commit, branch, tag or
  merge base) on two axes, Standards (does the code follow the repository's
  documented standards?) and Spec (does it do what the originating ticket or
  spec asked?), in parallel subagents. Use when the user wants a branch, a pull
  request or work in progress reviewed, or asks to "review since X".
---

Review the changes since a fixed point the user names, on two axes:

- **Standards**: does the code follow the repository's documented standards?
- **Spec**: does the code do what the originating ticket or spec asked for?

Each axis runs in its own subagent with a fresh context, so neither sees the
other's reasoning, and this skill puts their reports side by side.

The environment, meaning the `CLAUDE.md` files and rules loaded for this
repository, may name the ticketing system. Where it says nothing, the ticket
references in the commits and the tools available show which one it is.

## 1. Pin the fixed point

The fixed point is whatever the user named: a commit, a branch, a tag, `main`,
`HEAD~5`. If they named none, ask for it.

The diff is `git diff --merge-base <fixed-point>` plus the untracked files
(`git ls-files --others --exclude-standard`). List the commits with
`git log <fixed-point>..HEAD --oneline`.

Confirm the fixed point resolves (`git rev-parse <fixed-point>`) and the diff
is non-empty before going further. A bad ref or an empty diff stops the review
here, with the reason, rather than inside two subagents.

## 2. Find the spec

Look for the originating spec in this order:

1. Ticket references in the commit messages (`#123`, `Closes #45`, `PROJ-67`),
   fetched from the ticketing system with its tool, full body and comments.
2. A path or ticket the user passed.
3. A spec file under `docs/`, `specs/` or `.scratch/` matching the branch name
   or the feature.
4. Otherwise ask the user where the spec is. If there is none, the Spec axis
   is skipped and the report says "no spec available".

## 3. Find the standards

Collect every file in the repository that documents how code is written:
`CODING_STANDARDS.md` and `CONTRIBUTING.md` whenever they exist, the
repository's `CLAUDE.md` files and `.claude/rules/`, and `GLOSSARY.md` and the
ADRs for the domain terms and decisions the change touches.

On top of what the repository documents, the Standards axis always carries the
**smell baseline** below: a fixed set of code smells from chapter 3 of Martin
Fowler's _Refactoring_, which applies even when the repository documents
nothing. Two rules bind it:

- **The repository overrides.** A documented standard always wins; where it
  endorses something the baseline would flag, the smell is dropped.
- **Always a judgement call.** Each smell is a labeled heuristic ("possible
  Feature Envy"), never a hard violation. Anything tooling already enforces is
  skipped.

Each smell reads _what it is_, then _how to fix it_:

- **Mysterious Name**: a function, variable or type whose name doesn't reveal
  what it does or holds. Rename it; if no honest name comes, the design is
  murky.
- **Duplicated Code**: the same logic shape in more than one hunk or file of
  the change. Extract the shared shape and call it from both.
- **Feature Envy**: a method that reaches into another object's data more
  than its own. Move the method onto the data it envies.
- **Data Clumps**: the same few fields or parameters keep traveling together,
  a type wanting to be born. Bundle them into one type and pass that.
- **Primitive Obsession**: a primitive or string standing in for a domain
  concept that deserves its own type. Give the concept its own small type.
- **Repeated Switches**: the same `switch` or `if` cascade on the same type
  recurs across the change. Replace it with polymorphism, or one map both
  sites share.
- **Shotgun Surgery**: one logical change forces scattered edits across many
  files of the diff. Gather what changes together into one module.
- **Divergent Change**: one file or module edited for several unrelated
  reasons. Split it so each module changes for one reason.
- **Speculative Generality**: abstractions, parameters or hooks added for
  needs the spec doesn't have. Delete them; inline back until a real need
  shows.
- **Message Chains**: long `$a->b()->c()->d()` navigation the caller
  shouldn't depend on. Hide the walk behind one method on the first object.
- **Middle Man**: a class or function that mostly delegates onward. Cut it and
  call the real target directly.
- **Refused Bequest**: a subclass or implementer that ignores or overrides
  most of what it inherits. Drop the inheritance and use composition.

## 4. Run both subagents in parallel

Start both subagents together, in the foreground, and collect the reports they
return. Each prompt ends with: "Perform this review yourself, without invoking
a skill or starting further agents."

The **Standards** prompt carries:

- both diff commands and the commit list
- the standards files found in step 3, and the smell baseline pasted in full,
  since the subagent has no other access to it
- the brief: "Report, per file and hunk where relevant, (a) every place the
  diff violates a documented standard, citing the file and the rule, and (b)
  every baseline smell you spot, named, with the hunk quoted. Mark each
  finding as a hard violation or a judgement call: a documented standard can
  be hard, a baseline smell is always a judgement call, and a documented
  standard overrides the baseline. Skip anything tooling enforces. Under 400
  words."

The **Spec** prompt carries:

- both diff commands and the commit list
- the path or the fetched contents of the spec
- the brief: "Report (a) requirements the spec asked for that are missing or
  partial, (b) behavior in the diff that wasn't asked for, and (c)
  requirements that look implemented but where the implementation looks
  wrong. Quote the spec line for each finding. Under 400 words."

Without a spec, only the Standards subagent runs.

## 5. Report

Present the two reports under `## Standards` and `## Spec` headings, verbatim
or lightly cleaned, each finding kept on its own axis and in its own order.
End with one line: the number of findings per axis and the worst issue within
each axis. A change can pass one axis and fail the other: code that follows
every standard can build the wrong thing, and code that does exactly what the
ticket asked can break the conventions. A single verdict across both would let
the passing axis hide the failing one.

## Credits

Based on Matt Pocock's `code-review` skill:
https://github.com/mattpocock/skills/tree/main/skills/engineering/code-review
