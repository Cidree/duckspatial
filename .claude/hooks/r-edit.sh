#!/bin/bash
command -v jq >/dev/null || exit 0
# After an edit under R/: warn on legacy dev-API helper names.
f=$(jq -r '.tool_input.file_path // ""')
[[ "$f" =~ /R/[^/]+\.R$ ]] || exit 0
[[ "$f" == */R/dev_api_aliases.R ]] && exit 0
if hits=$(grep -nE '\b(sql_ident|assert_logic)\(' "$f"); then
  echo "Legacy dev-API names in $f (use .ddbs_* instead):" >&2
  echo "$hits" >&2
  exit 2
fi
