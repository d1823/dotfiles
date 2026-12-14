---
name: import-skill
description: Import another author's skill verbatim, with local changes kept as small, visible deltas, or re-sync an imported skill with its upstream.
disable-model-invocation: true
---

Import the skill the user names. Its upstream text lands **verbatim**: the wording, emphasis and line layout are the skill's behavior, tuned by its author against failures you can't see. A paraphrase loses that, even when it reads cleaner. An emphatic line that looks redundant is usually the emphasis.

## Import

1. Clone the upstream repository into the session's scratch folder and note its commit. Take every file of the skill: references, templates, scripts. Skip files meant for other harnesses, such as `agents/openai.yaml`.
2. When `claude/.claude/skills/<local-name>/` already exists, collect its local additions first, as below.
3. Copy the files unchanged into `claude/.claude/skills/<local-name>/` in this repository.
4. Write the skill's `UPSTREAM` file, as below.
5. Apply the deltas, as below.
6. Check, as below, and report: every delta with its reason, and how each difference of an existing version was classified.

## The UPSTREAM file

Every imported skill carries a file named `UPSTREAM` beside its `SKILL.md`, recording what it was imported from:

```
repository: <clone URL>
path: <the skill's folder in that repository>
commit: <full hash of the upstream commit imported>
```

It is the base the deltas are measured against: without it, a diff can't tell local changes from later upstream ones. Nothing in the skill points to it, so it never loads into context. Every import and re-sync rewrites it.

## Existing versions

Local additions carry over automatically: they are there for a reason.

- **With an `UPSTREAM` file**: diff upstream at its commit against the local files; every difference is a delta and carries over.
- **Without one**, ported by hand: compare meaning by meaning, and classify each local difference against upstream.
  - **Rewording**: upstream says the same in other words. Upstream's wording wins; drop it.
  - **Addition**: upstream has nothing on this point. Carry it over as a delta, at the line it belongs to.
  - **Override**: local says something different on a point upstream covers. Carry it over when the file's `git log` gives a reason for it; without one, it is the user's call.

## Deltas

A **delta** is one local change, made in place at the line it changes. When it overrides upstream behavior, it replaces that line; it never contradicts it from elsewhere in the file. Only these are deltas:

- the frontmatter `name`, set to the local name, and other imported skills under their local names (headings keep upstream's wording)
- a local addition carried over from an existing version
- what the environment provides instead of upstream's setup: the issue tracker, paths, harness tools
- the language of code examples
- American spelling
- an addition the user asked for

Everything else stays as written: no rewording, shortening, merging, softening or re-wrapping. End the file with a Credits section naming the author, the upstream skill and its URL.

## Check

- A `diff` against upstream shows only the deltas.
- `UPSTREAM` names the commit the files were copied from.
- The frontmatter parses, and its name matches the folder.
- Every skill it calls exists locally and is model-invocable.

## Re-sync

For a skill already imported, three-way merge each file: `git merge-file -p <local> <upstream at the UPSTREAM commit> <upstream now>`. Take upstream's added files whole, and move `UPSTREAM` to the new commit, even when upstream changed nothing in the skill. Then check and report as on import.

A merge conflict is resolved one of two ways:

- When the local side of the conflict differs from upstream only by mechanical deltas (local names, the language of code examples, American spelling), take upstream's side and re-apply those deltas to it.
- Otherwise it is a **collision**, as is upstream deleting a file that holds a delta. A collision is the user's call, and it holds the whole skill: apply none of that skill's changes and leave its `UPSTREAM` where it is until the user settles it, so the next merge still shows every pending change.
