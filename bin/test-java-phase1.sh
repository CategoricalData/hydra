#!/usr/bin/env bash
# Regression test for #672 Step B: bin/lib/java-phase1.sh lets a sync stay Haskell-free after a source edit only when
# the Java driver can regenerate every changed package and the edit cannot make a dependent's dist/json stale.
# A stub stands in for bin/update-json.sh. Temp root: the repo's bin/ symlinked, plus a synthetic registry and dist/.
# Needs only bash, jq and python3.

set -euo pipefail

HYDRA_ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
TMP="$(mktemp -d -t test-672-java-phase1-XXXXXX)"
trap 'rm -rf "$TMP"' EXIT
fail() { echo "FAIL: $*" >&2; exit 1; }

R="$TMP/root"
mkdir -p "$R/packages/hydra-kernel" "$R/packages/hydra-pg" "$R/dist/json/hydra-kernel/src/main/json"
ln -s "$HYDRA_ROOT_DIR/bin" "$R/bin"
echo '{"packages": ["hydra-kernel", "hydra-pg"]}' > "$R/hydra.json"
echo '{"dependencies": [], "textualSources": "all"}' > "$R/packages/hydra-kernel/package.json"
echo '{"dependencies": ["hydra-kernel"]}' > "$R/packages/hydra-pg/package.json"
MOD="$R/dist/json/hydra-kernel/src/main/json/m.json"
echo '{"name": "m", "definitions": [{"term": {"name": "f", "signature": "s1", "body": "b1"}}]}' > "$MOD"

# The stub driver rewrites the kernel module per $STUB (body: new term body; sig: new signature; fail: exit 1).
cat > "$TMP/update-json.sh" <<STUB
#!/usr/bin/env bash
echo "\$*" >> "$TMP/calls"
case "\$STUB" in
    body) echo '{"name": "m", "definitions": [{"term": {"name": "f", "signature": "s1", "body": "b2"}}]}' > "$MOD" ;;
    sig) echo '{"name": "m", "definitions": [{"term": {"name": "f", "signature": "s2", "body": "b2"}}]}' > "$MOD" ;;
    *) exit 1 ;;
esac
STUB
chmod +x "$TMP/update-json.sh"
# The local-host gate is stubbed too: $GATE (default false: dist/java missing or stale), and so is the published-host
# seeder: $SEED (default: it fails, so the driver runs on the published host).
printf '#!/usr/bin/env bash\necho "no published host here"\nexit 1\n' > "$TMP/seed-fails"
chmod +x "$TMP/seed-fails"
run() { STUB="$1" HYDRA_UPDATE_JSON="$TMP/update-json.sh" HYDRA_LOCAL_HOST_GATE="${GATE:-false}" \
    HYDRA_SEED_LOCAL_HOST="${SEED:-$TMP/seed-fails}" "$HYDRA_ROOT_DIR/bin/lib/java-phase1.sh" --root "$R" "${@:2}"; }

out="$(run body hydra-pg)" && fail "a Haskell-DSL package should not qualify"
[ "$out" = "hydra-pg's sources changed and it is not .hydra-sourced, so the Java driver cannot regenerate it" ] \
    || fail "unexpected reason: $out"
[ ! -e "$TMP/calls" ] || fail "the driver should not run when a stale package does not qualify"

out="$(run body hydra-kernel 2>/dev/null)" || fail "a body-only kernel edit should stay Haskell-free: $out"
[ "$(cat "$TMP/calls")" = "--package hydra-kernel" ] || fail "unexpected driver calls: $(cat "$TMP/calls")"

out="$(run sig hydra-kernel 2>/dev/null)" && fail "a kernel signature change with a Haskell-DSL dependent should fall back"
[ "$out" = "hydra-kernel's interface changed and its dependent hydra-pg is not .hydra-sourced" ] \
    || fail "unexpected reason: $out"

out="$(run fail hydra-kernel 2>/dev/null)" && fail "a driver failure should fall back"
[ "$out" = "the Java driver failed on hydra-kernel" ] || fail "unexpected reason: $out"

# Once the dependent is .hydra-sourced too, an interface change regenerates it after the kernel.
echo '{"dependencies": ["hydra-kernel"], "textualSources": "all"}' > "$R/packages/hydra-pg/package.json"
echo '{"name": "m", "definitions": [{"term": {"name": "f", "signature": "s1", "body": "b1"}}]}' > "$MOD"
rm -f "$TMP/calls"
out="$(run sig hydra-kernel 2>/dev/null)" || fail "an interface change with .hydra-sourced dependents should stay Haskell-free: $out"
[ "$(tr '\n' ' ' < "$TMP/calls")" = "--package hydra-kernel --package hydra-pg " ] \
    || fail "the dependent should be regenerated after the kernel: $(cat "$TMP/calls")"

# With dist/java current, the driver parses on the local host.
echo '{"name": "m", "definitions": [{"term": {"name": "f", "signature": "s1", "body": "b1"}}]}' > "$MOD"
rm -f "$TMP/calls"
out="$(GATE=true run body hydra-kernel 2>/dev/null)" || fail "a body-only edit on the local host should stay Haskell-free: $out"
[ "$(cat "$TMP/calls")" = "--local-host --package hydra-kernel" ] \
    || fail "the driver should run on the local host: $(cat "$TMP/calls")"

# With dist/java missing or stale, the seeder brings it current first, so the driver still parses on the local host.
rm -f "$TMP/calls"
out="$(SEED=true run body hydra-kernel 2>"$TMP/err")" || fail "a cold tree the seeder fixes should stay Haskell-free: $out"
[ "$(cat "$TMP/calls")" = "--local-host --package hydra-kernel" ] \
    || fail "after seeding, the driver should run on the local host: $(cat "$TMP/calls")"
grep -q "seeded by the published host" "$TMP/err" || fail "the seeded case should say so: $(cat "$TMP/err")"
# If seeding fails, the driver runs on the published host and the log says why.
rm -f "$TMP/calls"
out="$(run body hydra-kernel 2>"$TMP/err")" || fail "a failed seed should still try the published host: $out"
[ "$(cat "$TMP/calls")" = "--package hydra-kernel" ] || fail "unexpected driver calls: $(cat "$TMP/calls")"
grep -q "published host (no published host here)" "$TMP/err" || fail "the seeder's reason should be logged: $(cat "$TMP/err")"

# A package which lists its .hydra modules (textualSources {"only": [...]}, #972) takes the Java path too; any other
# textualSources value does not.
echo '{"dependencies": ["hydra-kernel"], "textualSources": {"only": ["hydra.pg.model"]}}' > "$R/packages/hydra-pg/package.json"
rm -f "$TMP/calls"
out="$(run body hydra-pg 2>/dev/null)" || fail "a textualSources only package should take the Java path: $out"
[ "$(cat "$TMP/calls")" = "--package hydra-pg" ] || fail "unexpected driver calls: $(cat "$TMP/calls")"
echo '{"dependencies": ["hydra-kernel"], "textualSources": "main"}' > "$R/packages/hydra-pg/package.json"
out="$(run body hydra-pg 2>/dev/null)" && fail "a textualSources main package should not qualify"
[ "$out" = "hydra-pg's sources changed and it is not .hydra-sourced, so the Java driver cannot regenerate it" ] \
    || fail "unexpected reason: $out"

echo "PASS: #672 Java Phase 1 regenerates qualifying packages, seeds a cold dist/java, and falls back when a dependent could go stale"
