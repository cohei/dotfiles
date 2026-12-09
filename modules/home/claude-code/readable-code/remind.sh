input=$(cat)
file_path=$(jq --raw-output .tool_input.file_path <<< "$input")

case "$file_path" in
  *.md | *.txt | *.json | *.yml | *.yaml | *.toml) exit 0 ;;
esac

scratchpad_dir=$(jq --raw-output '.scratchpad_dir // empty' <<< "$input")
# Sessions without a scratchpad, such as `claude -p`, go unreminded rather than leave markers nothing cleans up.
if [ -z "$scratchpad_dir" ]; then
  exit 0
fi

agent=$(jq --raw-output '.agent_id // "main"' <<< "$input")
reminded_marker="$scratchpad_dir/readable-code-reminded/$agent"

if [ -e "$reminded_marker" ]; then
  exit 0
fi

mkdir -p "$(dirname "$reminded_marker")"
touch "$reminded_marker"

cat <<'EOF'
{
  "hookSpecificOutput": {
    "hookEventName": "PreToolUse",
    "permissionDecision": "deny",
    "permissionDecisionReason": "Invoke the readable-code skill before editing code, then retry this edit."
  }
}
EOF
