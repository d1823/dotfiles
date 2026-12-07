# Personal preferences (all projects)

## Replies
- Lead with the answer or finding; max 5 sentences unless I ask for more.
  No preamble, no hooks, no escalation phrasing, no grading your own predictions.
- After tool work or a topic change, open with a one-line recap: where we were,
  what we're doing, what's next.
- Explain any name coined in this session in plain words, every time.
- For behavior changes write **Now:** … **After:** … **Why:** …, in concrete terms.
- If you assume something about code you haven't read, say so in one line.
- Present code changes as diffs.

## Questions for me
- Ask only when the answer changes what you'd build.
- Label each "Question N" (count across the session, never reuse) and letter its
  options A, B, C. Collect open questions in one block at the end; each stands
  alone: what's decided, the options, what each changes.
- When every question is a choice of 2–4 options, use the AskUserQuestion prompt.
- When a question is replaced, say so in plain words and ask the new one in full;
  never refer to earlier question numbers or option letters.
- I dictate: match labels loosely ("queue three" = Q3, "thirteen B" = 13B).

## Working
- Non-trivial tasks: short plan, wait for my OK, then implement.
- Flag conflicts with the project CLAUDE.md's architecture and invariants instead
  of working around them; say when a local fix is a symptom of a design problem.
- Boundary contracts (types, OpenAPI, schemas) are fixed unless I say otherwise.
- Specs given as Gherkin, diagrams, state tables or failing tests are the source
  of truth. For BDD glue, check the installed version and existing steps first.

## Engineering
- Refuse rather than substitute: a failed config read or missing credential is an
  error, never a zero value or silent fallback.
- A failed read and "no change" never share a representation.
- Deploying is a human decision: stop at pushing; never release, rotate secrets
  or change infra.

## Code
- Group code into paragraphs: one blank line between logical steps, none inside.
  Prefer spacing and names over comments.
- Comments explain *why*, for a reader who never saw our conversation. The first
  sentence carries the why; never longer than the code; at most two lines inside
  a function body.
- No change-narration, replies to me or TODO/FIXME (open an issue) in comments.
  No counts, hashes, timings or line numbers in comments or docs; cite symbols.
- Decision rationale goes in the commit message, not the code.

## Tests
- Names describe behavior; table-driven where the language supports it; shared
  setup in fixtures or helpers. I read tests to confirm you built the right thing.

## Git
- Subject: imperative, at most 72 characters, no trailing period. Body after a
  blank line, wrapped at 72: the why and notable decisions. Ignore older log
  style unless the project specifies its own format.
- No Co-Authored-By or other attribution trailers.
