#!/usr/bin/env bash
# SessionStart hook: detect when the morph-agent-platform SKILL.md cache has
# drifted from repo truth, and emit a warning via additionalContext.
#
# Checks (cheap, no LLM):
#   1. live tool count + category count (from skill_engine/tools/*.py) vs the
#      "N tools, M categories" header documented in SKILL.md
#   2. repo HEAD short SHA vs the "Last verified ... `SHA`" line in SKILL.md
#
# Runs ONLY in the real repo (not the /tmp worktree). No-op (silent) otherwise
# and whenever nothing has drifted. Never blocks; only informs.

REPO="/Users/gauravc/dev/morph-agent-platform"
SKILL="/Users/gauravc/.claude/skills/morph-agent-platform/SKILL.md"

cwd=$(jq -r '.cwd // empty' 2>/dev/null)
[ -z "$cwd" ] && cwd="$CLAUDE_PROJECT_DIR"

case "$cwd" in
  /tmp/morph-shared-testing*|/private/tmp/morph-shared-testing*) exit 0 ;;
  "$REPO"|"$REPO"/*) : ;;   # real repo — continue
  *) exit 0 ;;
esac

[ -f "$SKILL" ] || exit 0
[ -d "$REPO/skill_engine/tools" ] || exit 0

# --- live counts (same grep documented in SKILL.md) ---
live_names=$(grep -rhoE 'name[[:space:]]*=[[:space:]]*"[a-z0-9_]+\.[a-z0-9_]+"' \
  "$REPO"/skill_engine/tools/*.py 2>/dev/null | sed -E 's/.*"([^"]+)".*/\1/' | sort -u)
live_tools=$(printf '%s\n' "$live_names" | grep -c . )
live_cats=$(printf '%s\n' "$live_names" | sed -E 's/\..*//' | sort -u | grep -c . )

# --- documented counts ("26 tools, 13 categories") ---
doc_line=$(grep -oE '\([0-9]+ tools, [0-9]+ categories\)' "$SKILL" | head -1)
doc_tools=$(printf '%s' "$doc_line" | grep -oE '[0-9]+ tools' | grep -oE '[0-9]+')
doc_cats=$(printf '%s' "$doc_line" | grep -oE '[0-9]+ categories' | grep -oE '[0-9]+')

# --- HEAD vs verified commit ---
head_sha=$(git -C "$REPO" rev-parse --short HEAD 2>/dev/null)
verified_sha=$(grep -oE 'Last verified:.*`[0-9a-f]+`' "$SKILL" | grep -oE '`[0-9a-f]+`' | tr -d '`' | head -1)

warn=""
if [ -n "$doc_tools" ] && { [ "$live_tools" != "$doc_tools" ] || [ "$live_cats" != "$doc_cats" ]; }; then
  warn="${warn}Tool drift: live=${live_tools} tools/${live_cats} categories, SKILL.md says ${doc_tools}/${doc_cats}. "
fi
# Only warn on HEAD if commits since verified_sha touched surfaces that can
# invalidate the cache — not on every unrelated commit.
if [ -n "$verified_sha" ] && [ -n "$head_sha" ] && [ "$head_sha" != "$verified_sha" ]; then
  touched=$(git -C "$REPO" log --oneline "${verified_sha}..HEAD" -- \
    AGENT_SPEC.md README.md skill_engine/ .claude/skills/ 2>/dev/null | grep -c . )
  if [ "${touched:-0}" -gt 0 ] 2>/dev/null; then
    warn="${warn}HEAD moved ${verified_sha}->${head_sha} with ${touched} commit(s) touching AGENT_SPEC/README/skill_engine/.claude/skills. "
  fi
fi

[ -z "$warn" ] && exit 0

msg="morph-agent-platform SKILL.md may be STALE. ${warn}Run the drift check in the skill's Self-update section, reconcile, then re-stamp Last verified."
jq -n --arg m "$msg" '{hookSpecificOutput:{hookEventName:"SessionStart",additionalContext:$m}}'
exit 0
