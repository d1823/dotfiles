---
name: to-jira
description: Draft a Jira issue from the conversation and create it only after the
  user approves the draft. Use only when the user explicitly asks for a Jira
  issue, ticket or task to be created; never decide on your own that one is
  needed.
---

Turn what the conversation settled into a Jira issue. The user approves every
issue before it exists: creating one notifies people and cannot be cleanly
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

- Assignee: always the user, from `atlassianUserInfo`.
- Priority: set it from severity. A critical bug goes up; features and routine
  work leave it unset, so the project default applies.
- Parent epic: only when the user names one. Never infer it.
- Leave every other field unset unless the user asks for it.

## Summary and description

The summary is an imperative sentence that says what the work achieves.

The description uses these sections, in this order:

- **Context**: why the work exists. Give figures with their source, and mark
  anything not measured as such.
- **What changes**: the approach, naming the code symbols involved, and the
  tradeoffs the conversation accepted.
- **Acceptance criteria**: checkable statements of the outcome.
- **Deploy notes**: only when deploying needs manual steps.

Write only what the conversation established or what you verified. Write it for
a reader who never saw the conversation.

## Approval

Show the full draft: project, type, summary, assignee, priority, parent and the
whole description, with a note on how each inferred value was inferred. End with:

> Shall I create it, or would you change anything?

Create the issue only on a clear go-ahead to this draft. A change request is not
approval: apply it, show the whole updated draft again and ask again. After
creating, give the issue key and link.
