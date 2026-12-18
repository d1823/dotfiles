# Entering a worktree

Instructions written for Claude Code name the `EnterWorktree` tool. In OpenCode, entering a worktree takes two steps,
both done before the first edit:

1. Create the worktree the way the repository prescribes, such as its own script, or with `opencode.worktree_create`.
2. Move this session into it with `opencode.session.move`, passing the worktree's directory. The session moves at the
   next safe boundary, so run commands that depend on the new directory in a later call.

The move makes the worktree the session's directory: shell commands run there by default, and the tmux window and
lazygit follow it. A session whose directory is already a worktree stays where it is.
