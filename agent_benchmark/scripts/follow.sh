#!/usr/bin/env bash
# Follows an agent's live transcript: the newest target/logs/<run>/*.jsonl, or the file given.
#   scripts/follow.sh [file]
set -euo pipefail
f="${1:-$(ls -t target/logs/*/*-attempt-*.jsonl 2>/dev/null | head -1)}"
[ -n "$f" ] || { echo "no transcript in target/logs yet" >&2; exit 1; }
echo "== $f" >&2
tail -n +1 -F "$f" 2>/dev/null | jq -rR --unbuffered '
  fromjson? // empty
  | if .type == "assistant" then
      .message.content[]?
      | if .type == "text" then "> " + .text
        elif .type == "tool_use" then "$ " + .name + " " + ((.input.command // .input.file_path // .input.pattern // "") | tostring | .[0:400])
        else empty end
    elif .type == "user" then
      .message.content[]? | select(.type == "tool_result")
      | "  < " + ((if (.content | type) == "string" then .content else ([.content[]?.text] | join(" ")) end) | gsub("\\s+"; " ") | .[0:200])
    elif .type == "result" then
      "== \(.subtype) after \(.num_turns) turns, \((.duration_ms // 0) / 1000 | floor)s, $\(.total_cost_usd)"
    else empty end'
