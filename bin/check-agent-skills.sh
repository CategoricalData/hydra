#!/usr/bin/env bash
# Validate the Agent Skills under .agents/skills/ with the reference validator
# (PyPI package skills-ref, command `agentskills validate`), and check the
# repository's own layout rules: each SKILL.md under 500 lines, and
# .claude/skills a symlink to ../.agents/skills (so skills appear once).
set -euo pipefail
cd "$(dirname "$0")/.."

fail=0
if [ "$(readlink .claude/skills 2>/dev/null)" != "../.agents/skills" ]; then
  echo "ERROR: .claude/skills must be a symlink to ../.agents/skills" >&2; fail=1
fi
if ! command -v agentskills >/dev/null 2>&1; then
  echo "ERROR: agentskills not found; install with: pip install skills-ref==0.1.1" >&2; exit 1
fi
for dir in .agents/skills/*/; do
  dir=${dir%/}
  agentskills validate "$dir" || fail=1
  lines=$(wc -l < "$dir/SKILL.md")
  if [ "$lines" -ge 500 ]; then
    echo "ERROR: $dir/SKILL.md has $lines lines (limit 499); move detail to references/" >&2; fail=1
  fi
done
exit $fail
