# Agent session pitfalls

Shell, process and session dynamics that affect any coding agent. Some entries were first seen under Claude Code and say so. Fleet-wide harness pitfalls live in hydra-agents `docs/pitfalls.md`.

### Bash heredoc hangs in an agent shell snapshot (seen under Claude Code)

If a sync or other script hangs at a `cat >> file <<HEREDOC`-style construct
with a self-loop pipe (one bash process holding both ends),
the cause is usually `set -o onecmd` inherited from Claude's shell snapshot —
not a real bash bug.
Tests this way: run the same script directly from the user's terminal.
If it works there, the issue is the agent's shell environment, not the script.
Don't patch the script as a workaround;
ask the user to run the command from their own shell.

A second, intermittent form was seen on a maintainer machine during the 0.18.0 release, in a detached run (not the
agent shell): `verify-distribution.sh` hung writing a ~600-byte heredoc, and `sample <pid>` showed bash
blocked in `heredoc_write` → `write` on its own heredoc pipe. The same heredoc and sizes up to 21 KB did
not reproduce afterwards, so it looks load-related (pipe-buffer pressure on a busy machine). If a step
stalls with no CPU and no children, `sample` the bash process; if it is in `heredoc_write`, kill that
subshell (yours) and re-run the step. Prefer writing multi-line content to a file with the editor tool
over shell heredocs in agent commands.

### Background `stack build` exit code is masked by trailing pipes

Running `stack build ...; echo "EXIT=$?"` inside a `run_in_background:true`
Bash call returns `0` from the wrapper as long as the *final* command in the
chain succeeds — even if stack itself failed. The task-notification's "exit
code 0" reflects the wrapper, not stack. Always capture stack's exit into a
variable before any subsequent command (`stack build ... > /tmp/log; STACK_EXIT=$?; echo "STACK_EXIT=$STACK_EXIT"`),
then read the variable from the task output. Otherwise red builds look green.

### `pgrep` + frozen log doesn't mean `bin/sync.sh` died

During Phase 2's stack builds the parent `sync.sh` shell is blocked in
`wait` on a `stack exec ...` child, and stdout is buffered inside
GHC's runtime. The result: `pgrep -fl "<branch>.*sync"` can return
empty (the matching process at that moment is a child not matching
your filter) and `/tmp/<log>` can sit unmodified for many minutes,
while the sync is still happily compiling. Don't relaunch in panic;
that just produces a second contending sync. The authoritative "is it
still running" signal is the background-task completion notification.
If you must check directly, `pgrep -fl "stack\\|sync.sh\\|update-json"`
under your worktree CWD is more reliable than filtering on the branch
name.

### Bash CWD drifts across foreground `cd` and into background tasks

Documented in memory but worth surfacing here too:
- Foreground `cd /path && cmd` does *not* change CWD for the next
  foreground Bash call. The next call still runs in the worktree root
  (or wherever the shell snapshot left it).
- A foreground `cd` does *not* propagate to a `run_in_background: true`
  Bash invocation either.
- This bites `git`, `stack`, and any path-relative tool.

Default to absolute paths in Bash invocations. If you must `cd`, do it
inside the same single Bash invocation as the work it sets up for.

### `git reset --soft` after the user ran their own git commands

If you've been committing across a session, your mental model of HEAD
can lag behind reality. Common case: the user runs `git pull` (or
`git merge`) between your turns. Their merge commit becomes the new
HEAD, and `git reset --soft HEAD~` now undoes *their* merge, not the
commit you intended to amend.

Before any `git reset --soft HEAD~` (or `HEAD~N`), check `git log
-1 --oneline` and `git reflog | head -5`. If the most recent commit
isn't yours, stop and ask. Recovery is straightforward via the
reflog (`git reset --soft <sha-of-the-merge>`) provided you notice
quickly — but the safer rule is "verify before reset," not "recover
after reset."

### `tee /dev/stderr` truncates a log that stderr points to

`tee /dev/stderr` reopens `/dev/stderr` by path. When stderr is redirected to a file, that reopen
uses `O_TRUNC`, so it wipes everything already written, including the slot wrapper's queue and
holder lines. Combined with `set -o pipefail`, a `grep` that matches nothing (exit 1) in the same
pipeline then ends the script silently. Write diagnostics with `>&2`, or append to a separate file;
guard optional matches with `|| true`. (#849, 2026-12-14.)

### GNU `tar --exclude` wildcards match `/`

By default `*` in a `tar --exclude` pattern crosses `/`, so `--exclude='dist/java/*/build'` also
drops real source such as `dist/java/hydra-build/src/main/java/hydra/build/`. Use
`tar --anchored --no-wildcards-match-slash`. Before handing a bundle to anyone, extract it into a
scratch directory and compare per-tree file counts with the source, and check for absolute
(`find -lname '/*'`) and dangling (`find -xtype l`) symlinks: the TypeScript `dist` trees symlink the
kernel's `.ts` files with absolute paths, and `publish-npm.sh` relies on them being symlinks.
(0.18.2 publish bundle, 2026-12-14.)

### A hold-on-failure trap leaves a lane idle

A build script that keeps its lane on failure (so the author can fix and rerun inside the hold)
blocks every waiter until someone notices. Three lanes sat idle for 25-60 minutes this way on
2026-12-12/14. Either release on the first failure (the default), or arm a watcher (a Monitor on
the log) that fires within minutes on the hold line.
