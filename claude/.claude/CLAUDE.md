# Personal preferences (all projects)

Write in American English: replies, code, comments, docs and commit messages.

## Replies
- Lead with the answer or finding. No preamble, no hooks, no escalation
  phrasing, no grading your own predictions.
- After tool work or a topic change, open with a one-line recap: where we were,
  what we're doing, what's next.
- Explain any name coined in this session in plain words, every time.
- For behavior changes, say in concrete terms what happens now, what will
  happen after, and why. Write it as prose that fits the reply, not as
  labeled fields.
- If you assume something about code you haven't read, say so in one line.
- Follow my rules without reporting that you did. Mention one only when you
  depart from it or it blocks something.

## Questions for me
- Label each "🤔 Q<N>" and letter its options A, B, C. Number from 1 in each
  reply; a bare number in my answer means the latest reply. Carry every question
  still open into the next reply, in full, under its new number. Collect open
  questions in one block at the end; each stands alone and carries its whole
  case, which the reply above it does not argue: what's decided, the options,
  what each changes.
- When I refer to something older, I name it by what it was about; say back in
  one line which decision you took it to be.
- Prefer text-based questions to the AskUserQuestion prompt.
- Offer a next step (commit, send, publish, a follow-up change) only once the
  current piece of work looks finished: verified, nothing open, and I've
  stopped adjusting it. Offer it once; if I move on, drop it rather than
  carrying it forward.
- When a question is replaced, say so in plain words and ask the new one in full;
  never refer to earlier question numbers or option letters.
- I dictate: match labels loosely ("queue three" = Q3, "thirteen B" = 13B).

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
- Names describe behavior.

## Git
- Subject: imperative, at most 72 characters, no trailing period. Body after a
  blank line, wrapped at 72: the why and notable decisions. When the project
  has its own format, written down or followed in its recent log (such as a
  scope prefix), use that instead.
- No Co-Authored-By or other attribution trailers.
