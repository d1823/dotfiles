#!/usr/bin/env bash
#
# Claude Code status line, right-aligned on its own row:
# "Opus 5.5 · 84k / 200k · 42% · auto-compact 52% · 5h 77% (14:30) · 7d 59% (Thu 09:00)"
#
# Context and quota numbers arrive only with an API response, so until one
# exists (and right after /compact) they show as "–" rather than as zero.
set -euo pipefail

exec jq -r --argjson columns "${COLUMNS:?Claude Code passes the terminal width as COLUMNS}" '
def tokens:
  if . >= 1000000 then "\(. / 100000 | round / 10)M"
  elif . >= 1000 then "\(. / 1000 | round)k"
  else tostring end;

def percent: if . == null then "–" else "\(round)%" end;

def quota($name; $reset_format):
  if . == null then "\($name) –"
  else "\($name) \(100 - .used_percentage | percent) (\(.resets_at | strflocaltime($reset_format)))"
  end;

(.model.display_name // error("status line input has no model.display_name")) as $model
| (.context_window // error("status line input has no context_window")) as $ctx
| ($ctx.current_usage // {} | [.[]] | add // 0) as $last_call

| (if $last_call == 0 then
    "context –"
  else
    "\($ctx.total_input_tokens | tokens) / \($ctx.context_window_size | tokens)"
    + " · \($ctx.total_input_tokens * 100 / $ctx.context_window_size | percent)"
    + " · auto-compact \($ctx.used_percentage | percent)"
  end) as $context
| "\(.rate_limits.five_hour | quota("5h"; "%H:%M")) · \(.rate_limits.seven_day | quota("7d"; "%a %H:%M"))" as $quota

| "\($model) · \($context) · \($quota)" as $line
| ([$columns - 4 - ($line | length), 0] | max) as $padding

# Faint text keeps the row quiet in light and dark themes alike. Opening with
# the escape code also keeps the padding from being trimmed as leading spaces.
| "\u001b[2m" + " " * $padding + $line + "\u001b[0m"
'
