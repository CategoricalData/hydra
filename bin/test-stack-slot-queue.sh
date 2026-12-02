#!/usr/bin/env bash
# Regression test for the first-come-first-served build-slot queue in bin/with-stack-slot.sh (#672).
#
# Runs real wrappers against a scratch lockfile (never the fleet's real lanes). Each wrapped "build" appends its id
# to an order file and checks mutual exclusion with an atomic mkdir. Covers: FIFO among ordinary waiters; the
# priority tier and FIFO within it; a SIGKILLed waiter (middle and head of the queue); a stopped waiter; --boost,
# --unboost and --pin; --timeout; reentrancy; exit status; a ticket whose pid was reused; 12 concurrent waiters; and
# mixed queues with waiters running the pre-queue version of the script (commit a7dd72203b), which takes no ticket.
#
# Timing-based (waiters are spaced 0.3 s apart), so it is not part of bin/test-regressions.sh; run it by hand after
# changing the wrapper. Takes about two minutes.
#
# Usage: bin/test-stack-slot-queue.sh [<new script> [<old script>]]
set -u
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
NEW="${1:-$ROOT/bin/with-stack-slot.sh}"
BASE="$(mktemp -d -t hydra-slot-queue.XXXXXX)"
trap 'rm -rf "$BASE"' EXIT
if [ -n "${2:-}" ]; then
  OLD="$2"
else
  OLD="$BASE/old-with-stack-slot.sh"
  git -C "$ROOT" show a7dd72203b:bin/with-stack-slot.sh > "$OLD" || { echo "cannot read the pre-queue script" >&2; exit 2; }
fi
FAILS=0
pass() { echo "PASS: $*"; }
fail() { echo "FAIL: $*"; FAILS=$((FAILS + 1)); }

setup() {
  T="$BASE/$1"
  rm -rf "${T:?}"; mkdir -p "$T/new" "$T/old"
  cp "$NEW" "$T/new/with-stack-slot.sh"; cp "$OLD" "$T/old/with-stack-slot.sh"
  LOCK="$T/lock"; : > "$T/order"
  unset HYDRA_STACK_SLOT_HELD
}
# job ID SECONDS: the wrapped command.
job() { printf 'id=%s; T=%s; d=%s; ' "$1" "$T" "$2"; cat <<'EOF'
echo "$id" >> "$T/order"
mkdir "$T/excl" 2>/dev/null || echo "VIOLATION:$id" >> "$T/violations"
sleep "$d"
rmdir "$T/excl"
EOF
}
# start WHICH ID DUR [extra args...]: launch a waiter in the background from its own directory (its "worktree").
start() {
  local which="$1" id="$2" dur="$3"; shift 3
  mkdir -p "$T/wt-$id"; [ -d "$T/wt-$id/.git" ] || git -C "$T/wt-$id" init -q
  ( cd "$T/wt-$id" && exec bash "$T/$which/with-stack-slot.sh" --lockfile "$LOCK" "$@" -- bash -c "$(job "$id" "$dur")" ) \
    > "$T/log-$id" 2>&1 &
  eval "PID_$id=$!"
}
order() { tr '\n' ' ' < "$T/order" | sed 's/ $//'; }
expect_order() {
  local got; got="$(order)"
  if [ "$got" = "$2" ]; then pass "$1 ($got)"; else fail "$1: expected '$2', got '$got'"; fi
  if [ -e "$T/violations" ]; then fail "$1: mutual exclusion violated: $(cat "$T/violations")"; fi
}
wait_all() { wait 2>/dev/null; }

# 1. FIFO among ordinary waiters.
setup fifo
start new H 3; sleep 0.5
for i in 1 2 3 4 5; do start new W$i 0.3; sleep 0.4; done
wait_all
expect_order "FIFO: ordinary waiters in arrival order" "H W1 W2 W3 W4 W5"

# 2. Priority tier first, FIFO within each tier.
setup priority
start new H 3; sleep 0.5
start new O1 0.3; sleep 0.3; start new O2 0.3; sleep 0.3
start new P1 0.3 --priority; sleep 0.3; start new O3 0.3; sleep 0.3; start new P2 0.3 --priority
wait_all
expect_order "priority tier first, FIFO within tiers" "H P1 P2 O1 O2 O3"

# 3. A killed (SIGKILL) waiter in the middle never blocks the queue.
setup killed
start new H 3; sleep 0.5
start new W1 0.3; sleep 0.3; start new W2 0.3; sleep 0.3; start new W3 0.3; sleep 0.5
kill -9 "$PID_W2"
wait_all
expect_order "SIGKILLed middle waiter is skipped" "H W1 W3"
left="$(ls "$LOCK.queue.d" 2>/dev/null | wc -l)"
[ "$left" = 0 ] && pass "no tickets left behind" || fail "tickets left: $(ls "$LOCK.queue.d")"

# 4. The head waiter killed while it waits in flock(); the next waiter takes over.
setup killed-head
start new H 3; sleep 0.5
start new W1 0.3; sleep 0.3; start new W2 0.3; sleep 1
kill -9 "$PID_W1"; pkill -9 -f "flock -w 1 9" -P "$PID_W1" 2>/dev/null
wait_all
expect_order "SIGKILLed head waiter is skipped" "H W2"

# 5. A boost mid-wait moves that worktree's waiter into the priority tier.
setup boost
start new H 4; sleep 0.5
start new W1 0.3; sleep 0.3; start new W2 0.3; sleep 0.3; start new W3 0.3; sleep 0.5
bash "$T/new/with-stack-slot.sh" --lockfile "$LOCK" --boost "$T/wt-W3" 2>/dev/null
wait_all
expect_order "boosted waiter goes next" "H W3 W1 W2"
[ ! -e "$LOCK.priority.d/wt-${T//\//_}_wt-W3" ] && pass "boost consumed on acquisition" || fail "boost marker left"

# 6. --timeout: gives up with 124 and leaves no ticket.
setup timeout
start new H 4; sleep 0.5
( mkdir -p "$T/wt-to" && git -C "$T/wt-to" init -q && cd "$T/wt-to" && bash "$T/new/with-stack-slot.sh" --lockfile "$LOCK" --timeout 2 -- true ) > "$T/log-to" 2>&1; rc=$?
[ "$rc" = 124 ] && pass "timeout exits 124" || fail "timeout rc=$rc"
wait_all
[ "$(ls "$LOCK.queue.d" | wc -l)" = 0 ] && pass "timeout leaves no ticket" || fail "ticket left after timeout"

# 7. Reentrancy: inside a held slot, a nested wrapper runs directly.
setup reentrant
out="$(HYDRA_STACK_SLOT_HELD=outer bash "$T/new/with-stack-slot.sh" --lockfile "$LOCK" -- echo nested 2>/dev/null)"
[ "$out" = nested ] && pass "reentrant pass-through" || fail "reentrant: got '$out'"

# 8. Exit status of the wrapped command is preserved.
setup status
( mkdir -p "$T/wt-st" && git -C "$T/wt-st" init -q && cd "$T/wt-st" && bash "$T/new/with-stack-slot.sh" --lockfile "$LOCK" -- bash -c "exit 7" ) 2>/dev/null; rc=$?
[ "$rc" = 7 ] && pass "exit status preserved" || fail "exit status rc=$rc"

# 9. A stale ticket whose pid was reused by another process is pruned.
setup pidreuse
mkdir -p "$LOCK.queue.d"
sleep 30 & SLEEPER=$!
printf 'start=1 arrival=1 worktree=ghost label=x\n' > "$LOCK.queue.d/1.00000000000000000001.$SLEEPER"
start new W1 0.2
wait "$PID_W1"
kill "$SLEEPER" 2>/dev/null
expect_order "reused-pid ticket pruned" "W1"

# 10. Stress: 12 waiters launched at once; each runs exactly once, never two at a time.
setup stress
start new H 2; sleep 0.5
for i in $(seq 1 12); do start new S$i 0.1; done
wait_all
n="$(grep -c . "$T/order")"
[ "$n" = 13 ] && pass "stress: all 13 ran once" || fail "stress: $n runs"
[ -e "$T/violations" ] && fail "stress: exclusion violated" || pass "stress: mutual exclusion held"

# 11. Mixed protocols: an old waiter that arrived first goes before new waiters.
setup mixed-old-first
start new H 3; sleep 0.5
start old OLD1 0.3; sleep 0.5
start new N1 0.3; sleep 0.3; start new N2 0.3
wait_all
expect_order "older-protocol waiter that arrived first keeps its place" "H OLD1 N1 N2"

# 12. Mixed protocols: an old ordinary waiter arriving after new waiters stands back.
setup mixed-old-last
start new H 3; sleep 0.5
start new N1 0.3; sleep 0.3; start new N2 0.3; sleep 0.5
start old OLD1 0.3
wait_all
expect_order "older-protocol waiter that arrived last waits its turn" "H N1 N2 OLD1"

# 13. Old holder, new waiters: the new queue waits for an old-protocol holder.
setup old-holder
start old H 3; sleep 0.5
start new N1 0.3; sleep 0.3; start new N2 0.3
wait_all
expect_order "new waiters queue behind an old-protocol holder" "H N1 N2"

# 14. --lanes shows the queue order.
setup lanes
start new H 4; sleep 0.5
start new W1 0.2; sleep 0.3; start new W2 0.2 --priority; sleep 0.3; start old OLD1 0.2; sleep 1.5
lanes="$(bash "$T/new/with-stack-slot.sh" --lockfile "$LOCK" --lanes 2>&1)"
echo "$lanes" | sed 's/^/    | /'
first="$(echo "$lanes" | grep -m1 '^ *1\.' )"; second="$(echo "$lanes" | grep -m1 '^ *2\.')"; third="$(echo "$lanes" | grep -m1 '^ *3\.')"
case "$first" in *priority*W2*) pass "--lanes: priority waiter first" ;; *) fail "--lanes first: $first" ;; esac
case "$second" in *ordinary*W1*) pass "--lanes: ordinary waiter second" ;; *) fail "--lanes second: $second" ;; esac
case "$third" in *older\ copy*) pass "--lanes: old-protocol waiter shown third" ;; *) fail "--lanes third: $third" ;; esac
wait_all
expect_order "lanes scenario order" "H W2 W1 OLD1"

# 15. A stopped (SIGSTOP) head waiter does not hold up the queue; it runs after it is continued.
setup stopped
start new H 3; sleep 0.5
start new W1 0.3; sleep 0.3; start new W2 0.3; sleep 0.5
kill -STOP "$PID_W1"; sleep 4
kill -CONT "$PID_W1"
wait_all
expect_order "stopped head waiter skipped, runs when continued" "H W2 W1"

# 16. A pin persists across acquisitions: the pinned worktree's next waiter is priority again.
setup pin
mkdir -p "$T/wt-P"; git -C "$T/wt-P" init -q
bash "$T/new/with-stack-slot.sh" --lockfile "$LOCK" --pin "$T/wt-P" 2>/dev/null
start new H 3; sleep 0.5
start new O1 0.3; sleep 0.3; start new P 0.3; sleep 5
start new H2 3; sleep 0.5
start new O2 0.3; sleep 0.3
( cd "$T/wt-P" && bash "$T/new/with-stack-slot.sh" --lockfile "$LOCK" -- bash -c "$(job P2 0.3)" ) > "$T/log-P2" 2>&1 &
wait_all
expect_order "pin keeps priority across acquisitions" "H P O1 H2 P2 O2"
[ -e "$LOCK.priority.d/pin-${T//\//_}_wt-P" ] && pass "pin marker kept" || fail "pin marker consumed"

# 17. Unboost before acquisition returns the waiter to its original ordinary place.
setup unboost
start new H 4; sleep 0.5
start new W1 0.3; sleep 0.3; start new W2 0.3; sleep 0.3
bash "$T/new/with-stack-slot.sh" --lockfile "$LOCK" --boost "$T/wt-W2" 2>/dev/null; sleep 1.5
bash "$T/new/with-stack-slot.sh" --lockfile "$LOCK" --unboost "$T/wt-W2" 2>/dev/null
wait_all
expect_order "unboosted waiter keeps its original place" "H W1 W2"

echo "== $FAILS failure(s)"
exit $((FAILS > 0))
