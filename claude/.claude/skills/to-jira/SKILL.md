---
name: to-jira
description: Draft a Jira issue from the conversation and create it only after the
  user approves the draft. Use only when the user explicitly asks for a Jira
  issue, ticket or task to be created; never decide on your own that one is
  needed.
disable-model-invocation: true
---

Turn what the conversation established into a Jira issue. The user approves
every issue before it exists: creating one notifies people and cannot be cleanly
undone.

## Where it goes

- Site: the one `getAccessibleAtlassianResources` returns. If it returns several
  and nothing points to one, ask.
- Project: infer it from the conversation first (issue keys mentioned, the
  branch name), then from the issue-key prefixes in `git log`. Ask only when
  you can't tell, such as when those sources disagree or there is no repository.
- Issue type: infer it from the project's own types, read with
  `getJiraProjectIssueTypesMetadata` each time, since every project has its own.
  Ask only when you can't tell.

## Fields

- Assignee: the user, from `atlassianUserInfo`, unless the conversation names
  someone else; then look that person up and assign them.
- Priority: set it from severity. A critical bug goes up; features and routine
  work leave it unset, so the project default applies.
- Parent epic: only when the user names one. Never infer it.
- Related tickets: when the conversation mentions one, propose a Jira issue link
  with its type ("Problem/Incident" from a support or network ticket to its
  fix; otherwise "Relates", "Blocks" or "Duplicate"). Create links together
  with the issue. Never list related tickets in the description.
- Status: leave it where the project starts new issues.
- Leave every other field unset unless the user asks for it.

## Summary

- An Issue (a bug) states what is happening now: "Proxy server process is
  running as root".
- A Task, Improvement or Story states the goal: "Stop the bandwidth tracker
  from sorting usage history".
- A sub-task of a story starts with `[FE]` or `[BE]` when the side is clear,
  because different people take each side.

## Description

The ticket is read by people as well as agents: teammates who pick it up cold
and may work without an agent, and non-developers who follow it. It records
what was established and why; it is not a specification. Its size follows what
the conversation settled, from a captured problem to a worked-out approach.

- Open with one or two short sentences that say what the ticket is about.
- **Context**: why the work exists. Figures are welcome, each with its source,
  and a link to that source inline next to the claim it backs. Mark anything not
  measured as such.
- **Approach**, only when the conversation settled one: a short paragraph on
  the chosen direction and the tradeoffs accepted. No code-level steps, sizes
  or safety analysis; those belong in the code and the commit message.
- **Related code**, optional: a bare list of the main entry points, without
  explanation.
- **Acceptance criteria**: checkable statements of the outcome, always present,
  even as a single line.
- **Deploy notes**, only for steps a normal deploy doesn't perform. Before
  writing one, have a subagent read the repository's deploy pipeline and drop
  every step it covers. Routine work, such as migrations, cache warmup, rolling
  out code and workers, and scheduled jobs, is assumed even without a pipeline
  definition. What remains is one-off work, such as a data cleanup before the
  deploy, a change that needs a non-default deploy option, or a new secret
  value to set. With nothing left, leave the section out.

Use headings only when the ticket has more than one paragraph.

Write only what the conversation established or what you verified, for a reader
who never saw the conversation.

## Data

Never include secrets (passwords, tokens, keys) or customers' personal data
(emails, names, payment details). Names of environment variables and
configuration keys are fine. Identify an account only by an internal ID or an
admin-panel URL, preferring the proxy ID.

## Sub-tasks

Create sub-tasks only when the user asks, for an issue that exists or is being
drafted. Give each a little more detail than a standalone issue would need,
since it carries one part of a larger piece of work. There is no fixed method
beyond that yet.

## Approval

Show the full draft: project, type, summary, assignee, priority, parent, links
and the whole description, with a note on how each inferred value was inferred.
List the images worth attaching: those the user shared in the conversation by
what they show, and for evidence the user has to capture, where to find it.
Images can't be attached through the connector; the user attaches them. End
with:

> Shall I create it, or would you change anything?

Create the issue only on a clear go-ahead to this draft. A change request is not
approval: apply it, show the whole updated draft again and ask again. After
creating, give the issue key and link.
