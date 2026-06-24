#!/usr/bin/env bash
# SessionStart hook: auto-activate the morph-agent-platform skill ONLY in the
# real repo (/Users/gauravc/dev/morph-agent-platform), NOT in the /tmp worktree.
# Emits additionalContext on stdout; no-op (no output) anywhere else.

cwd=$(jq -r '.cwd // empty' 2>/dev/null)
[ -z "$cwd" ] && cwd="$CLAUDE_PROJECT_DIR"

case "$cwd" in
  /tmp/morph-shared-testing*|/private/tmp/morph-shared-testing*)
    # temp worktree — explicitly do nothing
    exit 0 ;;
  /Users/gauravc/dev/morph-agent-platform|/Users/gauravc/dev/morph-agent-platform/*)
    jq -n '{hookSpecificOutput:{hookEventName:"SessionStart",additionalContext:"You are working in the morph-agent-platform repo. Before exploring or editing, load the morph-agent-platform skill — read /Users/gauravc/.claude/skills/morph-agent-platform/SKILL.md — for the repo map, platform tools, the agent-build pipeline, and the authoring rules. Skip the cold re-explore."}}'
    ;;
esac
exit 0
