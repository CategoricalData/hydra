#!/usr/bin/env bash
# with-stack-slot.sh — serialize shared-~/.stack GHC builds across the Hydra fleet.
#
# PROBLEM (#730): every worktree shares one ~/.stack (STACK_ROOT is unset), so two
# concurrent `stack build`s race on the global package DB and fail at link with no
# clear error, or drive the machine into memory pressure and get OOM-SIGKILL'd. The
# fleet historically serialized these by hand — the coordinator would `pgrep` for
# heavy builds before telling an agent "the slot is clear." That monitor is racy
# (two agents can both read "clear" at once) and cannot free a slot when a holder
# dies. This wrapper replaces it with a real mutex.
#
# THIS WRAPPER: acquires an exclusive flock() on a single shared lockfile, runs the
# wrapped command while holding it, and releases on exit. Any build that ultimately
# spawns a shared-~/.stack GHC compile must run *under* this wrapper. Because the lock
# is held for the whole child process tree (fd 9 is inherited), it does not matter
# whether the child runs `stack build` directly or three wrappers deep — the slot is
# serialized end to end, and it auto-releases the moment the holder tree exits or dies.
#
# USAGE
#   bin/with-stack-slot.sh [--timeout SECONDS] [--label TEXT] -- <command> [args...]
#   bin/with-stack-slot.sh <command> [args...]           # '--' optional if unambiguous
#   bin/with-stack-slot.sh --priority [...] -- <command> [args...]  # go ahead of ordinary waiters
#   bin/with-stack-slot.sh --boost <worktree>            # coordinator: promote that worktree's waiter
#   bin/with-stack-slot.sh --unboost <worktree>          # coordinator: withdraw a boost
#   bin/with-stack-slot.sh --pin <worktree>              # coordinator: boost that persists across acquisitions
#   bin/with-stack-slot.sh --unpin <worktree>            # coordinator: withdraw a pin
#   bin/with-stack-slot.sh --assign <worktree> A|B       # coordinator: pin a worktree to a build lane
#   bin/with-stack-slot.sh --lanes                       # show holders, each lane's queue in order, free memory
#
# QUEUE ORDER
#   Waiters get the slot first come, first served. Each waiter writes a ticket to <lockfile>.queue.d, and only the
#   waiter holding the oldest live ticket calls flock(); the others re-check their place every second. Priority
#   waiters (--priority, or a worktree a coordinator boosted or pinned) form a tier ahead of ordinary waiters, and
#   are first come, first served among themselves; a waiter boosted mid-wait joins the back of the priority tier.
#   A ticket whose process has gone (crash, SIGKILL, reaper) or whose pid was reused is deleted by the next waiter
#   that scans the queue, and a stopped waiter is skipped, so neither can block the queue. Waiters running an older
#   copy of this script take no ticket; they are found through /proc and placed by start time (see the wait loop).
#
# BUILD LANES
#   There are three slots ("lanes"), so three Haskell builds can run at once. Lane A
#   is the original slot on the shared ~/.stack. Lanes B and C each use their own STACK_ROOT
#   (~/.stack-laneB, ~/.stack-laneC; programs/ is a symlink to ~/.stack/programs, so GHC itself is
#   shared read-only), so the two lanes never write the same package database --
#   the race this wrapper exists to prevent (#730). Each worktree is pinned to one
#   lane (default A; see --assign) because its heads/haskell/.stack-work is built
#   against that lane's snapshot database: moving a worktree to the other lane
#   costs one full rebuild. Lanes B and C need more free memory to start
#   (HYDRA_STACK_SLOT_MEM_B / _MEM_C, default 9216 MB, vs 6144 MB for lane A).
#   While any build runs, on any lane, a memory guard makes builds yield in priority order:
#   when available memory drops below HYDRA_STACK_SLOT_PAUSE_MB (2560) the lowest-ranked
#   build pauses (SIGSTOP), it resumes above HYDRA_STACK_SLOT_RESUME_MB (5120), and it is
#   killed if memory falls below HYDRA_STACK_SLOT_KILL_MB (1024) while paused -- a failed
#   build is better than a livelocked machine. Rank: worktrees listed in
#   ~/.hydra-stack-slot.top (HYDRA_STACK_SLOT_TOP; the coordinator's top-priority list)
#   first, then priority waiters (--priority, --boost, --pin), then the rest; within a rank
#   the later start yields first. A build holding less than HYDRA_STACK_SLOT_FLOOR_MB (1024)
#   is never paused or killed. See "runtime memory guard" below.
#
# EXAMPLES
#   bin/with-stack-slot.sh --label "staging /sync" -- bin/sync.sh --hosts all --targets all
#   bin/with-stack-slot.sh -- heads/haskell/bin/test-distribution.sh hydra-kernel
#
# WRAPPING A BUILD ENTRY POINT
#   Entry points self-re-exec through this wrapper with a guard at the top:
#     if [ -z "${HYDRA_STACK_SLOT_HELD:-}" ]; then
#       exec "$SCRIPT_DIR/with-stack-slot.sh" --label "<script>" -- "$0" "$@"
#     fi
#   Internal scripts (transform-json-to-target.sh, assemble-*, cold-seed-*, verify-*,
#   update-json-*) need NO guard — they inherit the slot from the wrapped parent.
#
# ENVIRONMENT
#   HYDRA_STACK_SLOT_LOCK   lockfile path        (default: ~/.hydra-stack-slot.lock)
#   HYDRA_STACK_SLOT_WAIT   default -w seconds   (default: 0 = block indefinitely)
#   HYDRA_STACK_SLOT_STALE  stale-holder age (s) (default: 21600 = 6h; 0 disables)
#   HYDRA_STACK_SLOT_BYPASS =1 skips the lock entirely (escape hatch; logs a warning)
#   HYDRA_STACK_SLOT_PRIORITY =1 is the same as --priority
#   HYDRA_STACK_SLOT_LOCK_B lane B lockfile     (default: ~/.hydra-stack-slot-b.lock)
#   HYDRA_STACK_ROOT_B      lane B STACK_ROOT   (default: ~/.stack-laneB)
#   HYDRA_STACK_LANES       lane assignments    (default: ~/.hydra-stack-lanes; "<worktree> B" lines)
#   HYDRA_STACK_SLOT_HELD   set by this wrapper for its child tree; presence => reentrant
#                           pass-through (do not set by hand).
#
# COORDINATOR OVERRIDE
#   A wedged holder still owns a live flock (that is the point — a dead holder frees it
#   automatically). To force-break a genuinely stuck holder, a coordinator kills it:
#       fuser -k ~/.hydra-stack-slot.lock     # kills whoever holds the lock — use with care
#
# EXIT STATUS
#   The wrapped command's own exit status, EXCEPT:
#     124  timed out waiting for the slot (mirrors coreutils `timeout`)
#     125  usage / internal error before the command ran

set -euo pipefail

LOCKFILE="${HYDRA_STACK_SLOT_LOCK:-$HOME/.hydra-stack-slot.lock}"
LOCKFILE_A="$HOME/.hydra-stack-slot.lock"
LOCKFILE_B="${HYDRA_STACK_SLOT_LOCK_B:-$HOME/.hydra-stack-slot-b.lock}"
STACK_ROOT_B="${HYDRA_STACK_ROOT_B:-$HOME/.stack-laneB}"
LOCKFILE_C="${HYDRA_STACK_SLOT_LOCK_C:-$HOME/.hydra-stack-slot-c.lock}"
STACK_ROOT_C="${HYDRA_STACK_ROOT_C:-$HOME/.stack-laneC}"
LANES_FILE="${HYDRA_STACK_LANES:-$HOME/.hydra-stack-lanes}"
LOCK_OVERRIDE=0
[ -n "${HYDRA_STACK_SLOT_LOCK:-}" ] && LOCK_OVERRIDE=1
WAIT="${HYDRA_STACK_SLOT_WAIT:-0}"        # 0 => block until acquired
STALE="${HYDRA_STACK_SLOT_STALE:-21600}"  # 6h; 0 disables stale recovery
LABEL=""
PRIORITY="${HYDRA_STACK_SLOT_PRIORITY:-0}"
BOOST=""
UNBOOST=""
PIN=""
UNPIN=""
ASSIGN_WT=""
ASSIGN_LANE=""
SHOW_LANES=0

# lane_of <worktree>: prints A, B or C.
lane_of() {
  if [ -r "$LANES_FILE" ] && grep -qx "${1} B" "$LANES_FILE"; then echo B
  elif [ -r "$LANES_FILE" ] && grep -qx "${1} C" "$LANES_FILE"; then echo C
  else echo A; fi
}
lockfile_of_lane() {
  case "$1" in B) echo "$LOCKFILE_B" ;; C) echo "$LOCKFILE_C" ;; *) echo "$LOCKFILE_A" ;; esac
}
stack_root_of_lane() { case "$1" in B) echo "$STACK_ROOT_B" ;; C) echo "$STACK_ROOT_C" ;; esac; }

# ---- FIFO queue helpers (used by the wait loop and by --lanes) ---------------
# Each waiter owns a ticket file in <lockfile>.queue.d named <tier>.<key>.<pid>: tier 0 = priority, 1 = ordinary;
# key = a 20-digit nanosecond timestamp (arrival time, or the moment a boost or pin made it a priority waiter). The
# tickets sort into queue order, and only the waiter holding the first live ticket calls flock(), so the slot goes to
# waiters in arrival order within each tier instead of to whichever poll happens to land first. The file holds
# "start=<process start time> arrival=<ns> worktree=<name> label=<text>"; the start time lets a reused pid be told
# apart from the waiter that wrote the ticket.

# q_now_ns: the current time in nanoseconds (whole seconds where date has no %N, e.g. macOS).
q_now_ns() {
  local t
  t="$(date +%s%N 2>/dev/null || true)"
  case "$t" in ''|*N*) t="$(date +%s)000000000" ;; esac
  printf '%s' "$t"
}

# q_proc_stat <pid>: sets Q_STATE (one-letter process state), Q_PPID and Q_START (start time: clock ticks since boot
# on Linux, the `ps` lstart string elsewhere). Returns 1 if the process does not exist.
q_proc_stat() {
  Q_STATE="" Q_PPID="" Q_START=""
  if [ -r /proc/self/stat ]; then
    local s
    read -r s 2>/dev/null < "/proc/$1/stat" || return 1
    s="${s##*) }"            # drop "pid (comm) "; comm may contain spaces
    set -f; set -- $s; set +f
    Q_STATE="$1" Q_PPID="$2" Q_START="${20}"
  else
    kill -0 "$1" 2>/dev/null || return 1
    Q_START="$(ps -o lstart= -p "$1" 2>/dev/null | tr -s ' ' '_')"
    Q_STATE="$(ps -o state= -p "$1" 2>/dev/null)"; Q_STATE="${Q_STATE:0:1}"
    Q_PPID="$(ps -o ppid= -p "$1" 2>/dev/null | tr -d ' ')"
    [ -n "$Q_START" ] || return 1
  fi
}

# q_scan_tickets <queuedir>: sets Q_TICKETS to the live tickets in queue order. Deletes a ticket whose process is gone
# or whose pid now belongs to a different process (a crashed or reaper-killed waiter), so a dead waiter never blocks
# the queue. A stopped waiter (state T) keeps its ticket but is skipped, so it cannot hold the queue up either.
q_scan_tickets() {
  local LC_ALL=C f name pid start
  Q_TICKETS=()
  for f in "$1"/*.*.*; do
    [ -e "$f" ] || continue
    name="${f##*/}"; pid="${name##*.}"
    start=""
    read -r start _ 2>/dev/null < "$f" || true
    start="${start#start=}"
    if ! q_proc_stat "$pid" || [ "$Q_START" != "$start" ]; then
      rm -f "$f"
      continue
    fi
    [ "$Q_STATE" = T ] && continue
    Q_TICKETS+=("$f")
  done
}

# q_scan_legacy <lockfile> <holder pid>: sets Q_LEGACY to "<tier>.<key>.<pid>" entries, one per process waiting on
# this lock under an older copy of this script (which takes no ticket): a with-stack-slot.sh process with fd 9 open
# on the lockfile that is neither the holder nor a child of it. Tier 0 if it has an old-style priority pid file;
# key = its start time in ns, which is when it began waiting. Linux only (needs /proc); elsewhere Q_LEGACY is empty.
# Start times count clock ticks since boot, so they are converted with the boot time implied by the current clock
# and /proc/uptime (the same boot-based clock), not /proc/stat's btime, which drifts seconds from the wall clock
# over weeks of uptime and would misplace old waiters relative to ticketed ones.
q_scan_legacy() {
  local lock="$1" holder="$2" d p real tier key boot_ns hz up _rest
  local -a a
  Q_LEGACY=()
  [ -r /proc/self/stat ] || return 0
  real="$(readlink -f "$lock" 2>/dev/null || printf '%s' "$lock")"
  hz="$(getconf CLK_TCK 2>/dev/null || echo 100)"
  read -r up _rest 2>/dev/null < /proc/uptime || return 0
  case "$up" in *.[0-9][0-9]) ;; *) return 0 ;; esac
  [ "$hz" -gt 0 ] 2>/dev/null || return 0
  boot_ns=$(( $(q_now_ns) - 10#${up/./} * 10000000 ))
  for d in /proc/[0-9]*; do
    p="${d#/proc/}"
    [ "$p" = "$$" ] && continue
    [ "$p" = "$holder" ] && continue
    mapfile -d '' -t a 2>/dev/null < "$d/cmdline" || continue
    case "${a[1]:-}" in *with-stack-slot.sh) ;; *) continue ;; esac
    compgen -G "$lock.queue.d/*.*.$p" >/dev/null && continue
    [ "$(readlink "$d/fd/9" 2>/dev/null)" = "$real" ] || continue
    q_proc_stat "$p" || continue
    [ "$Q_STATE" = T ] && continue
    [ "$Q_PPID" = "$holder" ] && continue
    if [ -e "$lock.priority.d/pid-$p" ]; then tier=0; else tier=1; fi
    key=$(( boot_ns + Q_START * (1000000000 / hz) ))
    Q_LEGACY+=("$(printf '%d.%020d.%s' "$tier" "$key" "$p")")
  done
}

# q_holder_pid <lockfile>: the pid recorded in the holder metafile (empty if none).
q_holder_pid() {
  local line=""
  read -r line 2>/dev/null < "$1.holder" || true
  line="${line%% *}"
  case "$line" in pid=[0-9]*) printf '%s' "${line#pid=}" ;; esac
}

# q_before <a> <b>: true if entry name a ("<tier>.<key>.<pid>", either kind) sorts before b in queue order.
q_before() {
  local LC_ALL=C
  [[ "${1%.*}" < "${2%.*}" ]]
}

# ---- arg parsing ----------------------------------------------------------
while [ $# -gt 0 ]; do
  case "$1" in
    --timeout) WAIT="${2:?--timeout needs a value}"; shift 2 ;;
    --timeout=*) WAIT="${1#*=}"; shift ;;
    --label)   LABEL="${2:-}"; shift 2 ;;
    --label=*) LABEL="${1#*=}"; shift ;;
    --priority) PRIORITY=1; shift ;;
    --boost)   BOOST="${2:?--boost needs a worktree name}"; shift 2 ;;
    --unboost) UNBOOST="${2:?--unboost needs a worktree name}"; shift 2 ;;
    --pin)     PIN="${2:?--pin needs a worktree name}"; shift 2 ;;
    --unpin)   UNPIN="${2:?--unpin needs a worktree name}"; shift 2 ;;
    --assign)  ASSIGN_WT="${2:?--assign needs a worktree name}"; ASSIGN_LANE="${3:?--assign needs A, B or C}"; shift 3 ;;
    --lanes)   SHOW_LANES=1; shift ;;
    --lockfile) LOCKFILE="${2:?--lockfile needs a value}"; LOCK_OVERRIDE=1; shift 2 ;;
    --lockfile=*) LOCKFILE="${1#*=}"; LOCK_OVERRIDE=1; shift ;;
    --) shift; break ;;
    -*) echo "with-stack-slot: unknown option: $1" >&2; exit 125 ;;
    *) break ;;   # first non-option token starts the command
  esac
done

# ---- coordinator boost (no command) ----------------------------------------
# A boost marks a worktree so its next (or current) waiter counts as a priority
# waiter. The marker is consumed when that worktree acquires the slot. A pin is a boost that is
# never consumed: every waiter from that worktree is a priority waiter until --unpin (for
# release-priority work that builds repeatedly).
if [ -n "$BOOST$UNBOOST$PIN$UNPIN" ]; then
  [ "$LOCK_OVERRIDE" = 1 ] || LOCKFILE="$(lockfile_of_lane "$(lane_of "${BOOST:-${UNBOOST:-${PIN:-$UNPIN}}}")")"
  mkdir -p "${LOCKFILE}.priority.d"
  if [ -n "$PIN" ]; then
    : > "${LOCKFILE}.priority.d/pin-${PIN//\//_}"
    echo "with-stack-slot: pinned ${PIN}; its waiters go ahead of ordinary waiters until --unpin." >&2
  elif [ -n "$UNPIN" ]; then
    rm -f "${LOCKFILE}.priority.d/pin-${UNPIN//\//_}"
    echo "with-stack-slot: removed pin for ${UNPIN}." >&2
  elif [ -n "$BOOST" ]; then
    : > "${LOCKFILE}.priority.d/wt-${BOOST//\//_}"
    echo "with-stack-slot: boosted ${BOOST}; its waiter goes ahead of ordinary waiters (within ~30s)." >&2
  else
    rm -f "${LOCKFILE}.priority.d/wt-${UNBOOST//\//_}"
    echo "with-stack-slot: removed boost for ${UNBOOST}." >&2
  fi
  exit 0
fi

# ---- coordinator lane commands (no command) ---------------------------------
if [ -n "$ASSIGN_WT" ]; then
  case "$ASSIGN_LANE" in A|B|C) ;; *) echo "with-stack-slot: --assign lane must be A, B or C" >&2; exit 125 ;; esac
  touch "$LANES_FILE"
  grep -vx -e "${ASSIGN_WT} B" -e "${ASSIGN_WT} C" "$LANES_FILE" > "${LANES_FILE}.tmp" || true
  [ "$ASSIGN_LANE" != A ] && echo "${ASSIGN_WT} ${ASSIGN_LANE}" >> "${LANES_FILE}.tmp"
  mv "${LANES_FILE}.tmp" "$LANES_FILE"
  echo "with-stack-slot: ${ASSIGN_WT} -> lane ${ASSIGN_LANE} (its next Haskell build in the new lane is a full rebuild)." >&2
  exit 0
fi
if [ "$SHOW_LANES" = 1 ]; then
  for l in A B C; do
    lf="$(lockfile_of_lane "$l")"
    [ "$LOCK_OVERRIDE" = 1 ] && [ "$l" = A ] && lf="$LOCKFILE"
    h="$(sed -n 's/.*worktree=\([^ ]*\).*started=\([^ ]*\).*/\1 since \2/p' "${lf}.holder" 2>/dev/null | head -1 || true)"
    echo "lane $l: ${h:-free}"
    # The queue in the order the slot will be granted: ticketed waiters and older-protocol waiters merged.
    q_scan_tickets "${lf}.queue.d"
    q_scan_legacy "$lf" "$(q_holder_pid "$lf")"
    entries=()
    for t in ${Q_TICKETS[@]+"${Q_TICKETS[@]}"}; do entries+=("${t##*/}"); done
    entries+=(${Q_LEGACY[@]+"${Q_LEGACY[@]}"})
    n=0
    while IFS= read -r e; do
      [ -n "$e" ] || continue
      n=$((n + 1))
      tier="${e%%.*}"; key="${e#*.}"; key="${key%.*}"; pid="${e##*.}"
      [ "$tier" = 0 ] && kind=priority || kind=ordinary
      waited=$(( $(date +%s) - 10#${key:0:11} ))
      if [ -e "${lf}.queue.d/$e" ]; then
        desc="$(sed -n 's/^start=[^ ]* arrival=[^ ]* //p' "${lf}.queue.d/$e" 2>/dev/null)"
      else
        wt="$(readlink "/proc/$pid/cwd" 2>/dev/null | sed 's#.*/worktrees/##')"
        desc="cwd=${wt:-?} (older copy of with-stack-slot.sh: placed by start time; may still race other old waiters)"
      fi
      printf '  %2d. %-8s pid=%s waiting %ds %s\n' "$n" "$kind" "$pid" "$waited" "$desc"
    done < <(printf '%s\n' ${entries[@]+"${entries[@]}"} | LC_ALL=C sort -t. -k1,1 -k2,2)
    [ "$n" = 0 ] && echo "  (no waiters)"
  done
  echo "lane B worktrees: $(awk '$2=="B"{printf "%s ", $1}' "$LANES_FILE" 2>/dev/null || true)"
  echo "lane C worktrees: $(awk '$2=="C"{printf "%s ", $1}' "$LANES_FILE" 2>/dev/null || true)"
  awk '/^MemAvailable:/{printf "memory available: %d MB\n", $2/1024}' /proc/meminfo 2>/dev/null || true
  exit 0
fi

if [ $# -eq 0 ]; then
  echo "with-stack-slot: no command given (usage: with-stack-slot.sh [--timeout N] -- <cmd>...)" >&2
  exit 125
fi

# ---- bypass escape hatch --------------------------------------------------
if [ "${HYDRA_STACK_SLOT_BYPASS:-0}" = "1" ]; then
  echo "with-stack-slot: WARNING — HYDRA_STACK_SLOT_BYPASS=1, running WITHOUT the slot lock: $*" >&2
  # Mark the slot as "held" for the child tree even though we took no lock. Entry-point
  # guards re-exec through this wrapper whenever HYDRA_STACK_SLOT_HELD is unset, so
  # exec'ing without setting it makes wrapper -> script -> wrapper loop forever (observed:
  # 55k iterations). The marker is what terminates that recursion; bypass still takes no lock.
  export HYDRA_STACK_SLOT_HELD="bypass (HYDRA_STACK_SLOT_BYPASS=1; no lock held)"
  exec "$@"
fi

# ---- reentrancy guard -----------------------------------------------------
# The lock is NOT reentrant: flock() on a second fd from a descendant would
# block on the ancestor that already holds it -> self-deadlock. If we are
# already inside a held slot (env marker inherited from the outer wrapper),
# just run the command directly. This makes it safe to wrap BOTH a top-level
# entry point (e.g. sync.sh) and an inner step it calls (e.g. test-distribution.sh)
# without deadlock — the outermost wrapper owns the slot for the whole tree.
if [ -n "${HYDRA_STACK_SLOT_HELD:-}" ]; then
  echo "with-stack-slot: already inside slot ${HYDRA_STACK_SLOT_HELD}; running nested command directly: $*" >&2
  exec "$@"
fi

# ---- portable flock(1) shim ------------------------------------------------
# flock(1) is util-linux and DOES NOT EXIST on macOS/BSD, where the entire Hydra
# fleet's laptop tier runs. Without a shim, every entry point that re-execs through
# this wrapper (sync.sh, test.sh, run-bootstrapping-demo.sh, prepare-release.sh,
# regenerate-lexicon.sh, ...) dies with "flock: command not found" — and worse, a
# `flock -n 9` that fails with 127 is indistinguishable from "lock is held", so the
# script silently fell through to the blocking path and failed there too.
#
# We keep real flock(1) where it exists (Linux CI) because kernel-held locks release
# automatically when the holder dies. Where it does not, we emulate just the three
# forms this script uses (-n, blocking, -w SECONDS) with Perl's flock(), which binds
# the same advisory-lock syscall and is present in the macOS base system. Perl holds
# the lock on the inherited fd for as long as it runs, so we must NOT let it exit
# while we need the lock; instead we test acquisition and rely on our own fd 9.
if command -v flock >/dev/null 2>&1; then
  _slot_flock() { flock "$@"; }
elif command -v perl >/dev/null 2>&1; then
  # _slot_flock [-n | -w SECS] FD  — mirrors the flock(1) exit contract:
  #   0 = acquired, non-zero = not acquired (1 for -n, 1 for -w timeout).
  _slot_flock() {
    local mode="block" secs=0 fd
    case "${1:-}" in
      -n) mode="nb"; fd="${2:?}" ;;
      -u) mode="un"; fd="${2:?}" ;;
      -w) mode="timed"; secs="${2:?}"; fd="${3:?}" ;;
      *)  fd="${1:?}" ;;
    esac
    HYDRA_SLOT_FD="$fd" HYDRA_SLOT_MODE="$mode" HYDRA_SLOT_SECS="$secs" perl -e '
      my $fd   = $ENV{HYDRA_SLOT_FD};
      my $mode = $ENV{HYDRA_SLOT_MODE};
      my $secs = $ENV{HYDRA_SLOT_SECS} || 0;
      open(my $fh, ">&=", $fd) or exit 2;   # reuse the ALREADY-OPEN inherited fd
      my $LOCK_EX = 2; my $LOCK_NB = 4;
      if ($mode eq "un") {
        exit(flock($fh, 8) ? 0 : 1);        # LOCK_UN
      } elsif ($mode eq "nb") {
        exit(flock($fh, $LOCK_EX | $LOCK_NB) ? 0 : 1);
      } elsif ($mode eq "timed") {
        my $deadline = time + $secs;
        while (1) {
          exit 0 if flock($fh, $LOCK_EX | $LOCK_NB);
          exit 1 if time >= $deadline;
          select(undef, undef, undef, 0.2);
        }
      } else {
        exit(flock($fh, $LOCK_EX) ? 0 : 1);  # blocks in-kernel until acquired
      }
    '
  }
else
  echo "with-stack-slot: neither flock(1) nor perl is available; cannot serialize builds." >&2
  echo "with-stack-slot: install util-linux (Linux) or use HYDRA_STACK_SLOT_BYPASS=1 to skip the lock." >&2
  exit 125
fi

# Identify this holder. Prefer the git worktree name for human readability.
WORKTREE="$(git rev-parse --show-toplevel 2>/dev/null | sed 's#.*/worktrees/##' || echo "$PWD")"

# Pick this worktree's lane (an explicit --lockfile / HYDRA_STACK_SLOT_LOCK wins).
LANE=A
if [ "$LOCK_OVERRIDE" = 0 ] && [ "$(lane_of "$WORKTREE")" != A ]; then
  LANE="$(lane_of "$WORKTREE")"
  LOCKFILE="$(lockfile_of_lane "$LANE")"
  LANE_STACK_ROOT="$(stack_root_of_lane "$LANE")"
  if [ ! -d "$LANE_STACK_ROOT" ]; then
    echo "with-stack-slot: lane $LANE STACK_ROOT $LANE_STACK_ROOT does not exist; set it up (see BUILD LANES) or --assign ${WORKTREE} A." >&2
    exit 125
  fi
fi

# The metadata file sits next to the lock and records the current holder. It is
# advisory (for humans + stale detection); the flock() on $LOCKFILE is the real mutex.
METAFILE="${LOCKFILE}.holder"

acquire_epoch=$(date +%s)

# ---- queue ticket -----------------------------------------------------------
# Waiters started with --priority, or from a worktree a coordinator boosted (--boost) or pinned (--pin), are
# priority waiters (tier 0); everyone else is ordinary (tier 1). Each tier is first come, first served. A boost or
# pin applied mid-wait moves the waiter to the back of the priority tier (its key becomes the time of the boost), and
# withdrawing it returns the waiter to its original place among ordinary waiters.
PRIODIR="${LOCKFILE}.priority.d"
QUEUEDIR="${LOCKFILE}.queue.d"
mkdir -p "$PRIODIR" "$QUEUEDIR"

is_priority_waiter() {
  [ "$PRIORITY" = "1" ] || [ -e "$PRIODIR/wt-${WORKTREE//\//_}" ] || [ -e "$PRIODIR/pin-${WORKTREE//\//_}" ]
}

q_proc_stat $$ || { echo "with-stack-slot: cannot read this process's start time" >&2; exit 125; }
MY_START="$Q_START"
ARRIVAL="$(q_now_ns)"
TIER=""
KEY="$ARRIVAL"
TICKET=""

# (Re)write this waiter's ticket for the current TIER and KEY. Written to a dotfile first and renamed, so a reader
# never sees a partial ticket (dotfiles are not matched by the queue glob).
place_ticket() {
  local new tmp="$QUEUEDIR/.tmp-$$"
  new="$QUEUEDIR/${TIER}.$(printf '%020d' "$KEY").$$"
  printf 'start=%s arrival=%s worktree=%s label=%s\n' "$MY_START" "$ARRIVAL" "$WORKTREE" "${LABEL:-none}" > "$tmp"
  mv -f "$tmp" "$new"
  if [ -n "$TICKET" ] && [ "$TICKET" != "$new" ]; then rm -f "$TICKET"; fi
  TICKET="$new"
}

update_tier() {
  if is_priority_waiter; then
    if [ "$TIER" != 0 ]; then
      if [ "$PRIORITY" = 1 ] || [ -z "$TIER" ]; then KEY="$ARRIVAL"; else KEY="$(q_now_ns)"; fi
      TIER=0
      place_ticket
    fi
  elif [ "$TIER" != 1 ]; then
    TIER=1
    KEY="$ARRIVAL"
    place_ticket
  fi
  [ -e "$TICKET" ] || place_ticket
}

# Neither the ticket nor an old-protocol pid file (below) may outlive this waiter.
trap 'rm -f "$TICKET" "$PRIODIR/pid-$$" "$QUEUEDIR/.tmp-$$" "$QUEUEDIR/.legacy.$$"' EXIT
update_tier

# fd 9 carries the lock for the life of this shell (and its children, which
# inherit it). flock releases automatically when fd 9 closes — i.e. when this
# process and every child that inherited fd 9 have exited. That is exactly the
# "held for the whole build tree" semantics we want.
exec 9>"$LOCKFILE"

# ---- waiters running an older copy of this script ---------------------------
# Every worktree runs its own copy of this script, so until all have this version, some waiters use the old
# protocol: no ticket, polling flock() directly. They are found through /proc and take their place in the queue by
# start time (q_scan_legacy). The first ticketed waiter refreshes that list every 10s into $QUEUEDIR/.legacy; other
# waiters read the file. A ticketed waiter with no old-protocol waiter ahead of it writes the old protocol's
# priority pid file, which makes old ordinary waiters stand back (they yield to any live pid file), so they keep
# their arrival order too. Old *priority* waiters ignore pid files and can still win a race; that only lasts while
# old copies remain in use.
LEGACY_FILE="$QUEUEDIR/.legacy"
LEGACY_SCANNED_AT=-1000

refresh_legacy() {
  q_scan_legacy "$LOCKFILE" "$(q_holder_pid "$LOCKFILE")"
  printf '%s\n' ${Q_LEGACY[@]+"${Q_LEGACY[@]}"} > "$LEGACY_FILE.$$"
  mv -f "$LEGACY_FILE.$$" "$LEGACY_FILE"
  LEGACY_SCANNED_AT=$SECONDS
}

# Sets LEGACY_AHEAD to the number of live old-protocol waiters that come before this waiter.
count_legacy_ahead() {
  local e pid mine="${TICKET##*/}"
  LEGACY_AHEAD=0
  [ -r "$LEGACY_FILE" ] || return 0
  while IFS= read -r e; do
    [ -n "$e" ] || continue
    pid="${e##*.}"
    kill -0 "$pid" 2>/dev/null || continue
    q_before "$e" "$mine" && LEGACY_AHEAD=$((LEGACY_AHEAD + 1))
  done < "$LEGACY_FILE"
}

# Sets POSITION (0 = next) and QUEUE_LEN from the live tickets and the old-protocol waiters ahead of this one.
# Returns 0 if this waiter may try for the slot now.
queue_position() {
  local i
  q_scan_tickets "$QUEUEDIR"
  POSITION=-1
  for i in "${!Q_TICKETS[@]}"; do
    if [ "${Q_TICKETS[$i]}" = "$TICKET" ]; then POSITION=$i; break; fi
  done
  QUEUE_LEN=${#Q_TICKETS[@]}
  if [ "$POSITION" = 0 ] && [ $(( SECONDS - LEGACY_SCANNED_AT )) -ge 10 ]; then refresh_legacy; fi
  count_legacy_ahead
  if [ "$LEGACY_AHEAD" = 0 ]; then : > "$PRIODIR/pid-$$"; else rm -f "$PRIODIR/pid-$$"; fi
  POSITION=$(( POSITION + LEGACY_AHEAD ))
  [ "$POSITION" = 0 ]
}

# ---- who-holds-it reporting + stale note ----------------------------------
# flock() itself is auto-released if the holder dies, so a crashed holder never
# actually keeps the mutex. The stale check below only inspects the *advisory*
# METAFILE and warns; it never force-breaks a live flock (which would defeat the
# whole point). We warn loudly if someone appears wedged.
report_holder() {
  if [ -r "$METAFILE" ]; then
    echo "with-stack-slot: slot currently held by:" >&2
    sed 's/^/    /' "$METAFILE" >&2
  fi
}

# First in line and the lock is free: take it without waiting.
if ! { queue_position && _slot_flock -n 9; }; then
  report_holder
  # Stale-metadata note (informational only; flock liveness is authoritative).
  if [ "$STALE" != "0" ] && [ -r "$METAFILE" ]; then
    held_epoch=$(sed -n 's/.*startedEpoch=\([0-9]*\).*/\1/p' "$METAFILE" | head -1)
    if [ -n "$held_epoch" ] && [ "$held_epoch" != "0" ]; then
      age=$(( acquire_epoch - held_epoch ))
      if [ "$age" -gt "$STALE" ]; then
        echo "with-stack-slot: WARNING — recorded holder is ${age}s old (> ${STALE}s stale threshold)." >&2
        echo "with-stack-slot:   flock is still live, so the process is alive but wedged, OR" >&2
        echo "with-stack-slot:   the metafile is stale. Inspect the pid above; a coordinator may" >&2
        echo "with-stack-slot:   override with:  fuser -k ${LOCKFILE}   (kills the holder — use with care)." >&2
      fi
    fi
  fi

  if [ "$WAIT" = "0" ]; then
    echo "with-stack-slot: waiting for the build slot (blocking; set --timeout N to bound the wait)..." >&2
  else
    echo "with-stack-slot: waiting up to ${WAIT}s for the build slot..." >&2
  fi
  # Only the waiter at the head of the queue calls flock(); the rest re-check their place every second. The head
  # waits in flock() for up to 1s at a time, so the kernel hands it the lock the moment the holder releases, and a
  # priority waiter that arrives (or is boosted) meanwhile still goes first.
  last_report=""
  while :; do
    if [ "$WAIT" != "0" ]; then
      left=$(( WAIT - ($(date +%s) - acquire_epoch) ))
      if [ "$left" -le 0 ]; then
        echo "with-stack-slot: timed out after ${WAIT}s waiting for the slot; giving up." >&2
        exit 124
      fi
    fi
    update_tier
    if queue_position; then
      _slot_flock -w 1 9 && break
      continue
    fi
    [ "$TIER" = 0 ] && tier_name=priority || tier_name=ordinary
    report="$((POSITION + 1)) of $((QUEUE_LEN + LEGACY_AHEAD)) (${tier_name})"
    if [ "$report" != "$last_report" ]; then
      echo "with-stack-slot: lane ${LANE} queue position ${report}" >&2
      last_report="$report"
    fi
    sleep 1
  done
fi

# ---- we hold the slot -----------------------------------------------------
# HOLDER_DESC's started/startedEpoch are stamped HERE, after acquisition, not at
# script entry — a holder that waited hours in queue and just started building must
# report an age of ~0s, not the full wait time. Stamping this before the blocking
# _slot_flock call (the original bug) made the stale-holder warning above measure
# queue-wait time instead of hold time, firing false "may be wedged" alerts on any
# build that simply queued for a long time — exactly what a busy fleet does daily.
# startedEpoch is what stale detection parses: `date -d` (GNU-only) is unavailable on
# BSD/macOS, and `date -Is` is likewise GNU-only, so neither may be used here.
HOLDER_DESC="pid=$$ lane=${LANE} worktree=${WORKTREE} label=${LABEL:-none} started=$(date '+%Y-%m-%dT%H:%M:%S%z') startedEpoch=$(date +%s) cmd=[$*]"
printf '%s\n' "$HOLDER_DESC" > "$METAFILE"
waited=$(( $(date +%s) - acquire_epoch ))
echo "with-stack-slot: acquired build slot after ${waited}s — ${HOLDER_DESC}" >&2

# Leave the queue: drop this waiter's ticket and pid file, and consume any boost.
rm -f "$TICKET" "$PRIODIR/pid-$$" "$PRIODIR/wt-${WORKTREE//\//_}"

# Clear the advisory metafile when we release, whatever the outcome.
cleanup() { : > "$METAFILE" 2>/dev/null || true; }
trap cleanup EXIT

# ---- disk-headroom guard (hydra-agents#3) ---------------------------------
# Checked HERE, after acquiring the slot, not before: a build that queued for
# hours could see disk free up or fill up during the wait, so the only check
# that matters is the one taken right before we actually let a build proceed.
# ~6GB is this fleet's measured .stack-work footprint (dist/ + install/) for
# a single worktree's full Haskell build (see docs/history/haskell-as-host-cost.md);
# two incidents of root disk hitting 0 while a build was already in flight,
# dying mid-write with ENOSPC, motivated this fail-fast guard over silent
# corruption. Sourced from the hydra-agents checkout (generic, project-agnostic
# function); only the 6144 MB threshold here is Hydra-specific.
# In an ordinary clone (an outside contributor's fork) there is no harness, and the
# guards are skipped quietly; in the fleet layout a missing lib still warns, since
# it means the external worktree is unpopulated.
case "$(git rev-parse --git-common-dir 2>/dev/null)" in
  *hydra.git) FLEET_LAYOUT=true ;;
  *) FLEET_LAYOUT=false ;;
esac
DISK_CHECK_LIB="$(git rev-parse --show-toplevel 2>/dev/null)/../../external/agents/bin/lib-disk-check.sh"
if [ -r "$DISK_CHECK_LIB" ]; then
  # shellcheck disable=SC1090
  . "$DISK_CHECK_LIB"
  # Waits instead of failing (Desk card slot-disk-guard-wait, 2026-12-14): an abort here cost the waiter its place in
  # a queue it may have sat in for hours, while disk usually recovers within the hour (a build finishes, staging
  # clears a cache). Like the memory guard below, the slot stays held while waiting. Re-checks every minute, up to
  # 1 h; the first miss leaves one note in staging's inbox, so someone frees space.
  disk_waited=0
  disk_noted=false
  while ! ha_check_disk_headroom 6144; do
    if [ "$disk_waited" -ge 3600 ]; then
      echo "with-stack-slot: disk headroom did not recover within 1 h; giving up" >&2
      exit 1
    fi
    if [ "$disk_noted" = false ] && [ "$FLEET_LAYOUT" = true ]; then
      disk_inbox="$(git rev-parse --show-toplevel 2>/dev/null)/../staging/claude-hydra-messages/inbox"
      if [ -d "$disk_inbox" ]; then
        printf '# Disk low: a lane-%s build is waiting for headroom\n\n%s holds lane %s and is waiting (up to 1 h) for 6144 MB free on /; %s MB free now. Free some disk, or it gives up and exits 1.\n' \
          "$LANE" "$WORKTREE" "$LANE" "$(df -Pm . 2>/dev/null | tail -1 | awk '{print $4}')" \
          > "$disk_inbox/$(date -u +%Y-%m-%dT%H-%M-%SZ)-disk-wait-${WORKTREE//\//_}.md" 2>/dev/null || true
      fi
      disk_noted=true
    fi
    sleep 60
    disk_waited=$((disk_waited + 60))
  done
elif [ "$FLEET_LAYOUT" = true ]; then
  echo "with-stack-slot: hydra-agents disk-check lib not found at $DISK_CHECK_LIB; skipping the guard (not fatal)." >&2
fi

# ---- memory-headroom guard (hydra-agents lib-mem-check.sh) ----------------
# Also checked after acquiring the slot, but this one WAITS instead of failing:
# memory pressure usually passes (a build finishes, a session exits). We keep
# the slot while waiting, so no other heavy build starts on a box that's out of
# room. On 2026-10-30 alpha froze (livelock, no OOM kill) when a slot was granted
# with swap ~93% full: a haskell sync's ghc (2.7 GB) and then update-json-main
# (3.5 GB and climbing) exhausted RAM + swap. 6144 MB covers one such sync's
# peak with a margin. Waits up to 6 h (HYDRA_STACK_SLOT_HEADROOM_WAIT), re-checking every minute.
# HA_MEM_CHECK_SKIP=1 bypasses it for a deliberate human override.
MEM_CHECK_LIB="$(git rev-parse --show-toplevel 2>/dev/null)/../../external/agents/bin/lib-mem-check.sh"
if [ -r "$MEM_CHECK_LIB" ]; then
  # shellcheck disable=SC1090
  . "$MEM_CHECK_LIB"
  case "$LANE" in B) mem_needed="${HYDRA_STACK_SLOT_MEM_B:-9216}" ;; C) mem_needed="${HYDRA_STACK_SLOT_MEM_C:-9216}" ;; *) mem_needed=6144 ;; esac
  # Wait up to HYDRA_STACK_SLOT_HEADROOM_WAIT seconds (default 6 h, was 1 h). Giving up only sends this build to the back of
  # the queue, and the next waiter on this lane needs the same headroom, so a short limit just loses queue time (12-29/30:
  # #326, #1071, #672-scala and secB each lost a day-long place this way).
  if ! ha_wait_mem_headroom "$mem_needed" "${HYDRA_STACK_SLOT_HEADROOM_WAIT:-21600}" 60; then
    exit 1
  fi
elif [ "$FLEET_LAYOUT" = true ]; then
  echo "with-stack-slot: hydra-agents mem-check lib not found at $MEM_CHECK_LIB; skipping the guard (not fatal)." >&2
fi

# Run the wrapped command while holding fd 9. Children inherit fd 9, so the lock
# stays held until the entire tree exits. Capture status to return it verbatim.
# Export the reentrancy marker so nested wrappers pass through instead of deadlocking.
export HYDRA_STACK_SLOT_HELD="$HOLDER_DESC"

# ---- lanes B and C: own STACK_ROOT --------------------------------------------
if [ "$LANE" != A ]; then
  export STACK_ROOT="$(stack_root_of_lane "$LANE")"
fi

# ---- runtime memory guard (every lane): pause and kill by priority ------------
# Every build this wrapper runs, on any lane, keeps a record in RUNDIR (one file per build: its rank, start time,
# resident memory and paused flag), and its guard reads all of them, so under memory pressure the builds yield in
# priority order rather than by lane. Rank 0 = a worktree named in TOPFILE (one worktree per line, kept by the
# coordinator: the top-priority list); 1 = acquired as a priority waiter (--priority, --boost, --pin); 2 = ordinary.
# Within a rank the build that started later yields first.
#   - Below PAUSE_MB available, the lowest-ranked build pauses (SIGSTOP); only one build is paused at a time.
#   - Below KILL_MB while paused, that build is killed: a failed build is better than a livelocked machine. Its
#     memory comes back, and if pressure persists the next-lowest build pauses. After a kill, no other build is
#     killed for KILL_SETTLE seconds, so the freed memory shows up before the guard judges again.
#   - At RESUME_MB the paused build resumes.
# A build whose process tree holds less than FLOOR_MB is never paused or killed (an idle lane hold frees nothing).
# So the highest-ranked build keeps running as long as any other build can give way. Builds run by an older copy of
# this script keep no record and are invisible here; their own guards behave as before (lanes B and C only).
# Desk memory-guard-priority (2026-12-18): the lane-only guard killed critical lane-B runs while lane A ran
# lower-priority work, and killed an idle land-chain hold that used almost no memory.
GUARD_PID=""
GUARD_REC=""
MEMINFO="${HYDRA_STACK_SLOT_MEMINFO:-/proc/meminfo}"
if [ -r "$MEMINFO" ] && [ "${HYDRA_STACK_SLOT_GUARD:-1}" != 0 ]; then
  PAUSE_MB="${HYDRA_STACK_SLOT_PAUSE_MB:-2560}"
  RESUME_MB="${HYDRA_STACK_SLOT_RESUME_MB:-5120}"
  KILL_MB="${HYDRA_STACK_SLOT_KILL_MB:-1024}"
  FLOOR_MB="${HYDRA_STACK_SLOT_FLOOR_MB:-1024}"
  GUARD_TICK="${HYDRA_STACK_SLOT_GUARD_TICK:-10}"
  KILL_SETTLE="${HYDRA_STACK_SLOT_KILL_SETTLE:-30}"
  RUNDIR="${HYDRA_STACK_SLOT_RUNDIR:-$HOME/.hydra-stack-slot.running.d}"
  TOPFILE="${HYDRA_STACK_SLOT_TOP:-$HOME/.hydra-stack-slot.top}"
  mkdir -p "$RUNDIR"
  if [ -r "$TOPFILE" ] && grep -qxF "$WORKTREE" "$TOPFILE"; then GUARD_RANK=0
  elif [ "$TIER" = 0 ]; then GUARD_RANK=1
  else GUARD_RANK=2; fi
  GUARD_START="$(q_now_ns)"
  GUARD_REC="$RUNDIR/$LANE.$$"
  # descendants <root> <skip>: all PIDs under <root>, excluding the <skip> subtree.
  descendants() {
    ps -eo pid=,ppid= | awk -v r="$1" -v s="$2" '
      { par[$1] = $2; pids[n++] = $1 }
      END {
        changed = 1; in_[r] = 1
        while (changed) {
          changed = 0
          for (i = 0; i < n; i++) {
            p = pids[i]
            if (!(p in in_) && (par[p] in in_) && p != s) { in_[p] = 1; changed = 1 }
          }
        }
        for (p in in_) if (p != r) print p
      }'
  }
  # tree_rss_mb <root> <skip>: resident MB of <root>'s descendants, excluding the <skip> subtree.
  tree_rss_mb() {
    local p total=0 kb
    for p in $(descendants "$1" "$2"); do
      kb="$(awk '/^VmRSS:/{print $2}' "/proc/$p/status" 2>/dev/null)"
      total=$(( total + ${kb:-0} ))
    done
    echo $(( total / 1024 ))
  }
  # kill_settled: true if no build was killed in the last KILL_SETTLE seconds.
  kill_settled() {
    local last=0
    read -r last 2>/dev/null < "$RUNDIR/.last-kill" || true
    [ $(( $(date +%s) - ${last:-0} )) -ge "$KILL_SETTLE" ]
  }
  # guard_pick <pause|kill|resume>: the wrapper pid whose build should act now (empty if none). pause: the
  # lowest-ranked unpaused build, but only while no build is paused; kill: the lowest-ranked paused build;
  # resume: the highest-ranked paused build. pause and kill consider only builds holding at least FLOOR_MB.
  # pause also needs at least one OTHER unpaused build: pausing frees no memory, it only lets another build finish
  # and release its own, so pausing the only running build waits forever (#901: CI's single inference-cost guard
  # was paused at 2 GB available and never resumed, in batch 52 and again on 1dcdd3a67e). Records of dead builds
  # are removed.
  guard_pick() {
    local f pid line
    for f in "$RUNDIR"/[ABC].*; do
      [ -e "$f" ] || continue
      pid="${f##*.}"
      case "$pid" in ''|*[!0-9]*) continue ;; esac
      if ! kill -0 "$pid" 2>/dev/null; then rm -f "$f"; continue; fi
      line=""
      read -r line 2>/dev/null < "$f" || true
      [ -n "$line" ] && printf '%s pid=%s\n' "$line" "$pid"
    done | awk -v mode="$1" -v floor="$FLOOR_MB" '
      {
        delete v
        for (i = 1; i <= NF; i++) { k = $i; sub(/=.*/, "", k); x = $i; sub(/^[^=]*=/, "", x); v[k] = x }
        r = v["rank"] + 0; s = v["start"]; m = v["rss"] + 0; p = v["paused"] + 0; id = v["pid"]
        if (p == 1) anypaused = 1
        if (p != 1 && m >= floor) unpaused++
        if (mode == "resume") {
          if (p != 1) next
          if (best == "" || r < br || (r == br && s < bs)) { best = id; br = r; bs = s }
        } else {
          if (m < floor) next
          if (mode == "pause" && p == 1) next
          if (mode == "kill" && p != 1) next
          if (best == "" || r > br || (r == br && s > bs)) { best = id; br = r; bs = s }
        }
      }
      END { if (mode == "pause" && (anypaused || unpaused < 2)) best = ""; print best }'
  }
  (
    me="$BASHPID"; paused=0
    log() { echo "with-stack-slot[lane $LANE guard] $(date -u +%H:%M:%S): $*" >&2; }
    trap 'rm -f "$GUARD_REC" "$GUARD_REC.tmp"' EXIT
    trap 'exit 0' TERM
    while kill -0 "$$" 2>/dev/null; do
      rss="$(tree_rss_mb "$$" "$me")"
      printf 'rank=%s start=%s rss=%s paused=%s worktree=%s\n' "$GUARD_RANK" "$GUARD_START" "$rss" "$paused" \
        "$WORKTREE" > "$GUARD_REC.tmp" && mv -f "$GUARD_REC.tmp" "$GUARD_REC"
      avail=$(awk '/^MemAvailable:/{print int($2/1024)}' "$MEMINFO")
      if [ "$paused" = 1 ] && [ "$avail" -lt "$KILL_MB" ] && kill_settled && [ "$(guard_pick kill)" = "$$" ]; then
        date +%s > "$RUNDIR/.last-kill"
        log "only ${avail} MB available while paused (< ${KILL_MB}); killing this build (rank ${GUARD_RANK}, ${rss} MB) to protect the machine"
        for p in $(descendants "$$" "$me"); do kill -TERM "$p" 2>/dev/null; kill -CONT "$p" 2>/dev/null; done
        sleep 10
        for p in $(descendants "$$" "$me"); do kill -KILL "$p" 2>/dev/null; done
        exit 0
      elif [ "$paused" = 0 ] && [ "$avail" -lt "$PAUSE_MB" ] && [ "$(guard_pick pause)" = "$$" ]; then
        log "only ${avail} MB available (< ${PAUSE_MB}); pausing this build (rank ${GUARD_RANK}, ${rss} MB; it ranks lowest)"
        for p in $(descendants "$$" "$me"); do kill -STOP "$p" 2>/dev/null; done
        paused=1
      elif [ "$paused" = 1 ] && [ "$avail" -ge "$RESUME_MB" ] && [ "$(guard_pick resume)" = "$$" ]; then
        log "${avail} MB available again; resuming"
        for p in $(descendants "$$" "$me"); do kill -CONT "$p" 2>/dev/null; done
        paused=0
      fi
      sleep "$GUARD_TICK"
    done
  ) &
  GUARD_PID=$!
fi

set +e
"$@"
status=$?
set -e
[ -n "$GUARD_PID" ] && kill "$GUARD_PID" 2>/dev/null
[ -n "$GUARD_REC" ] && rm -f "$GUARD_REC" "$GUARD_REC.tmp"

exit "$status"
