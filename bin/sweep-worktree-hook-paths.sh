#!/usr/bin/env bash
# sweep-worktree-hook-paths.sh — repoint every worktree's .claude/settings.json hook
# commands from Hydra's retired bin/claude-hooks/ copies to the hydra-agents checkout
# (agentsDir in hydra-agents.json, normally ../../external/agents). Run once per
# machine BEFORE the commit that deletes bin/claude-hooks/ reaches the fleet (#583).
#
# WHY: .claude/settings.json is gitignored and seeded per worktree, so worktrees
# spawned by the old Hydra spawn script still run bin/claude-hooks/<hook>.sh from
# their own tree. Once a worktree picks up main without those files, its inbox,
# decisions, autonomy and stop hooks fail silently.
#
# What it changes, per settings.json:
#  - a command `bin/claude-hooks/<hook>.sh` (bare, ./-prefixed, or
#    "$CLAUDE_PROJECT_DIR"/-prefixed) becomes
#    "$CLAUDE_PROJECT_DIR"/<agentsDir>/bin/claude-hooks/<hook>.sh;
#  - coordination-hook.sh entries are dropped (the coordination wiki is retired);
#  - duplicate commands within one matcher group collapse to one, and groups or
#    events left empty are dropped.
# Everything else in the file (permissions, other hooks, defaultMode, ...) is kept.
# A file that needs no change is not rewritten. Writes are atomic (new file + mv).
#
# Idempotent. Dry run by default.
#
# Usage:
#   bin/sweep-worktree-hook-paths.sh                 # dry run over all worktrees
#   bin/sweep-worktree-hook-paths.sh --apply         # rewrite all worktrees
#   bin/sweep-worktree-hook-paths.sh [--apply] <worktree-path>...   # only these

set -euo pipefail

APPLY=""
if [ "${1:-}" = "--apply" ]; then
    APPLY=1
    shift
fi

command -v jq >/dev/null || { echo "error: jq is required" >&2; exit 1; }

THIS_ROOT="$(git rev-parse --show-toplevel)"
AGENTS_DIR="$(jq -r '.agentsDir // empty' "$THIS_ROOT/hydra-agents.json")"
[ -n "$AGENTS_DIR" ] || { echo "error: no agentsDir in $THIS_ROOT/hydra-agents.json" >&2; exit 1; }
PREFIX="\"\$CLAUDE_PROJECT_DIR\"/$AGENTS_DIR/bin/claude-hooks/"

# Every hook a rewritten command may point at must exist in the hydra-agents checkout.
HOOKS_ABS="$THIS_ROOT/$AGENTS_DIR/bin/claude-hooks"
for hook in inbox-hook.sh proposals-hook.sh decisions-hook.sh autonomy-hook.sh notification-hook.sh stop-hook.sh; do
    [ -x "$HOOKS_ABS/$hook" ] || { echo "error: $HOOKS_ABS/$hook missing or not executable" >&2; exit 1; }
done

WT_PATHS=()
if [ "$#" -gt 0 ]; then
    WT_PATHS=("$@")
else
    # Plain while-read loop, not mapfile: macOS ships bash 3.2.
    while IFS= read -r _wt_path; do
        [ -n "$_wt_path" ] && WT_PATHS+=("$_wt_path")
    done < <(git worktree list --porcelain | awk '/^worktree /{print $2}')
fi

# The jq rewrite. $prefix is the new command prefix (with trailing slash).
# shellcheck disable=SC2016
JQ_PROG='
  def old_hook:
    (capture("^(\\./|\"\\$CLAUDE_PROJECT_DIR\"/)?bin/claude-hooks/(?<h>[A-Za-z0-9._-]+\\.sh)$") | .h) // null;
  def fix:
    if (.command | type) == "string" and (.command | old_hook) != null
    then .command = ($prefix + (.command | old_hook))
    else . end;
  def coordination:
    (.command | type) == "string" and (.command | test("coordination-hook\\.sh$"));
  if (.hooks | type) == "object" then
    .hooks |= with_entries(
      .value |= (map(
        if (.hooks | type) == "array" then
          .hooks |= (map(fix) | map(select(coordination | not))
                     | reduce .[] as $h ([]; if any(.[]; . == $h) then . else . + [$h] end))
        else . end
      ) | map(select((.hooks | type) != "array" or (.hooks | length) > 0)))
    ) | .hooks |= with_entries(select((.value | type) != "array" or (.value | length) > 0))
  else . end
'

# Fail fast on a broken program rather than reporting every file as unparseable.
echo '{}' | jq --arg prefix "$PREFIX" "$JQ_PROG" >/dev/null

echo "Hook-path sweep: bin/claude-hooks/ -> $AGENTS_DIR/bin/claude-hooks/"
[ -z "$APPLY" ] && echo "(dry run; pass --apply to rewrite)"
echo

changed=0
for wt in "${WT_PATHS[@]}"; do
    base="$(basename "$wt")"
    f="$wt/.claude/settings.json"
    case "$base" in
        hydra.git) continue ;;
    esac
    [ -f "$f" ] || { echo "  skip $base (no .claude/settings.json)"; continue; }
    if ! new="$(jq --arg prefix "$PREFIX" "$JQ_PROG" "$f")"; then
        echo "  FAIL $base (jq could not parse $f; left unchanged)" >&2
        continue
    fi
    if [ "$(jq -S . "$f")" = "$(printf '%s\n' "$new" | jq -S .)" ]; then
        echo "  ok   $base (already migrated)"
        continue
    fi
    changed=$((changed + 1))
    echo "  edit $base"
    diff <(jq -S . "$f") <(printf '%s\n' "$new" | jq -S .) | sed 's/^/         /' || true
    if [ -n "$APPLY" ]; then
        tmp="$f.tmp.$$"
        printf '%s\n' "$new" > "$tmp"
        chmod --reference="$f" "$tmp" 2>/dev/null || true
        mv -f "$tmp" "$f"
    fi
done

echo
if [ -n "$APPLY" ]; then
    echo "Done: $changed file(s) rewritten."
else
    echo "Dry run: $changed file(s) would be rewritten."
fi
