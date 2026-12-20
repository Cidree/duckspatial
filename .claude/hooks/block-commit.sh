#!/bin/bash
command -v jq >/dev/null || exit 0
# Ask for confirmation on any `git commit`: commits only when the user requests one.
cmd=$(jq -r '.tool_input.command // ""')
if grep -qE '(^|[;&|[:space:]])git[[:space:]]+(-[^[:space:]]+[[:space:]]+)*commit\b' <<<"$cmd"; then
  jq -n '{hookSpecificOutput:{hookEventName:"PreToolUse",permissionDecision:"ask",permissionDecisionReason:"Commit only if the user asked for it."}}'
fi
