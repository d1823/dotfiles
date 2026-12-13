---
name: retro
description: Look back over a coding session and propose changes to the
  agent's environment, so the next session goes better.
disable-model-invocation: true
---

Run a **retrospective** on a coding session. Its subject is the agent's
**environment**: the checks, pointers, rules and access that made the session
harder than it had to be. The code the session produced is out of scope. Only
propose: nothing changes until the user picks a candidate.

## 1. Load the style guide

Call the Skill tool for "writing-for-agents". It governs every steering file
a candidate proposes (a skill, a `CLAUDE.md`, a rule file). The report to the
user stays in plain prose.

## 2. Read the session

Read the primary record of the session the user names, defaulting to the
current one. Claude Code keeps each session as a JSONL file in
`~/.claude/projects/<project>/<session-id>.jsonl`, where `<project>` is the
session's working directory with every `/` and `.` replaced by `-`. To find an
earlier session, list that folder by modification time and match its opening
prompt against what the user described.

Mark every **struggle**: a long search for a file or fact, a mistake, a retry,
an expensive tool call, information the agent couldn't reach. Each candidate
in the report traces back to one of these moments; a candidate without one is
generic advice and is dropped.

## 3. Find candidates

Sort each struggle into one of these categories.

- **Navigation**: the agent took long to find a file or fact. Would a
  **navigation pointer** from a file it already reads have led it there? Are
  there hidden dependencies between files?
- **Automated checks**: the agent made a mistake a check could have caught:
  lint, types, tests, a filesystem rule. Read the repository's own check
  command first (its `composer.json`, `package.json` or `Makefile` scripts,
  its CI workflow), so a check that exists but sits unwired or broken becomes
  the finding, instead of a new one built beside it. A repository with no
  **guardrail** (no pre-commit hook and no CI job running its lint, type check
  and tests) is a finding of its own.
- **Coding standards**: `/code-review` missed a mistake, or a rule it enforces
  is wrong or unclear. Classify the violation first. A **mechanical** one (a
  fixed syntactic pattern, a banned function, an import shape, a file-location
  rule) gets a deterministic check: a custom rule in the repository's own
  linter, a pre-commit hook or a CI job, whichever its tooling makes cheapest.
  Only a genuine **judgement call** (cross-file consistency, matching the
  surrounding style) becomes prose. It goes in the repository's
  `CODING_STANDARDS.md` when one exists. Without one, offer both homes and let
  the user choose: a new `CODING_STANDARDS.md`, or a rule file scoped by
  `paths` to the files it governs.
- **CLAUDE.md weight**: the repository's `CLAUDE.md` or the global
  `~/.claude/CLAUDE.md` is large. Which of its instructions belong in a check
  or a scoped rule instead?
- **Tool economy**: a tool call cost far more than it returned. Can it be
  narrowed, or is a custom tool (a CLI, an MCP server) token-hungry?
- **No-ops**: a steering file is large. Which of its instructions change
  nothing the model wouldn't do by default?
- **Information access**: the agent needed information it couldn't reach.
  Could it get it: a dev server log teed to a file, read-only access to a
  third-party service?

## 4. Report

Present the candidates most severe first. For each, name the moment in the
session it comes from, the category, and the concrete change: which file,
what goes in it. Then ask which ones to act on.

## Reference

### Implementation and review

Work passes through two stages. The implementing agent carries the most
**context pressure**: it explores, writes code and debugs failures. The
reviewing agent receives a diff and needs no exploration. Standards therefore
belong to review, where there is room to apply them, and a check that fails
beats a sentence either agent may skip.

### Where fixes land

- `CLAUDE.md`, in the repository or global: loaded into every session, so it
  holds little beyond navigation pointers.
- `CODING_STANDARDS.md`: judgement calls for the reviewer, kept out of the
  implementing agent's context. `/code-review` reads it on its Standards axis.
- `.claude/rules/*.md`, in the repository or `~/.claude/rules/`: loaded only
  when the agent touches files matching the rule's `paths`, so a judgement
  call scoped to the files it governs costs nothing elsewhere.
- Docs: reference files, reached by pointers from other files. Look for an
  existing doc before writing a new one.
- Skills: reference whose description should stay in context, or commands the
  user types.

## Credits

Based on Matt Pocock's `retro` skill:
https://github.com/mattpocock/skills/tree/main/skills/engineering/retro
