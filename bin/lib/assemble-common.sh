#!/usr/bin/env bash
# Shared per-source-set digest helpers for Layer 2 assemblers.
#
# Each assembler script sources this file and uses the helpers below to
# implement per-source-set freshness checks. The digest layout is uniform
# across every target language:
#
#   dist/json/<pkg>/build/<set>/digest.json     — input digest (v1)
#   dist/<lang>/<pkg>/build/<set>/digest.json   — output digest (v2)
#
# where <set> ∈ {main, test}.
#
# Usage:
#   source "$HYDRA_ROOT_DIR/bin/lib/assemble-common.sh"
#   assemble_check_fresh <input_digest> <output_dir> <output_digest>
#   assemble_check_fresh_readonly <input_digest> <output_dir> <output_digest>
#   assemble_refresh_digest <input_digest> <output_dir> <output_digest>
#   compute_generator_stamp <target_lang>
#   generator_stamp_inputs <target_lang>
#   batch_emit_packages
#
# Digest helpers shell out to `digest-check` (Haskell exec). Caller
# must have $HYDRA_ROOT_DIR pointing at the worktree root.

# Compute a per-target generator-stamp hash, suitable for export as
# HYDRA_GENERATOR_STAMP before any assemble_check_fresh/refresh_digest
# call. The stamp is written into the per-target output digest by
# 'digest-check refresh' and re-read by 'digest-check fresh'; a mismatch
# triggers a cache miss even when the per-package input digest itself
# is byte-identical.
#
# Compositional structure: a host transform is a small dependency graph
# of three components, each of which has its own identity:
#
#   stamp(L) = hash(
#       kernel-id  = component_identity hydra-kernel,
#       coder-id   = component_identity hydra-L (or hydra-lisp for any L
#                    in {clojure, scheme, common-lisp, emacs-lisp}),
#       runtime-id = runtime_identity L
#   )
#
# This shape isolates invalidation: a kernel change invalidates every
# target's stamp; a Java-coder change invalidates only Java; a Python
# runtime edit invalidates only Python. The flat-blob predecessor
# invalidated every target on any heads/haskell/src/main/haskell edit,
# which was over-eager.
#
# component_identity is the swappable layer: today it always returns a
# local content hash (the package isn't published yet), but post-#370
# it will branch on published-vs-local and return a version string for
# published hosts. The composition above is unchanged either way.
#
# Output: a 16-char hex prefix of the SHA-256, short enough to live in a
# JSON string without bloating the digest file.
#
# See #347 (Merkle cache invalidation) and #370 (external versioned hosts).
# Identity of the coder copy the ACTIVE generator host actually executes (#831). component_identity
# fingerprints the coder's *authoring* source (e.g. coder.py), but a non-native generator host runs the
# coder compiled from the generated tree dist/<gen_host>/<coder-pkg> (e.g. the Java copy of the Python coder
# generates dist/python). Without this component, a python-only sync after a coder.py edit changes the
# source identity, regenerates with the STALE Java copy, and records that stale output as fresh under the
# new stamp; refreshing the Java copy later changes nothing the stamp sees. Hashing the copy makes the
# later java sync invalidate the dependent target. Absent copy (published-host mode) hashes as "absent".
generator_coder_copy_identity() {
    local coder_pkg="$1" gen_host
    gen_host="${GENERATOR_HOST:-$(generator_config '.default')}"
    [ -n "$gen_host" ] || { echo "generator_coder_copy_identity: no generator host" >&2; return 1; }
    local dir="$HYDRA_ROOT_DIR/dist/$gen_host/$coder_pkg/src/main"
    if [ ! -d "$dir" ]; then
        printf 'absent'
        return
    fi
    find "$dir" -type f 2>/dev/null | LC_ALL=C sort | xargs cat 2>/dev/null | shasum -a 256 | awk '{print $1}'
}

# Loudly warn when the generator host's compiled copy of <coder-pkg> is older than the coder's current
# input digest (the python-only-sync-after-coder-edit case, #831): output generated now would use a stale coder.
warn_if_generator_coder_stale() {
    local coder_pkg="$1" gen_host
    gen_host="${GENERATOR_HOST:-$(generator_config '.default')}"
    local in_digest="$HYDRA_ROOT_DIR/dist/json/$coder_pkg/build/main/digest.json"
    local copy_digest="$HYDRA_ROOT_DIR/dist/$gen_host/$coder_pkg/build/main/digest.json"
    if [ -f "$in_digest" ] && [ -f "$copy_digest" ] && [ "$in_digest" -nt "$copy_digest" ]; then
        echo "WARNING: the $gen_host copy of $coder_pkg (dist/$gen_host/$coder_pkg) is older than its source;" >&2
        echo "         generation will run a STALE coder. Run: bin/sync.sh --hosts $gen_host --targets $gen_host (#831)" >&2
    fi
}

compute_generator_stamp() {
    local inputs
    inputs="$(generator_stamp_inputs "$1")" || return 1
    generator_stamp_of_inputs "$inputs"
}

# The component identities the generator stamp hashes, one "<component>:<identity>" line each. export_generation_env
# exports them as HYDRA_GENERATOR_STAMP_INPUTS, so that bin/digest.sh can show what a mismatched stamp covered (#841).
generator_stamp_inputs() {
    local lang="$1"
    # #559: coder package is consumer config (languages.<lang>.coderPackage), not a hardcoded
    # case — lisp dialects declare "hydra-lisp" as data, a novel host declares its own.
    local coder_pkg
    coder_pkg="$(language_config "$lang" coderPackage)"
    local kernel_id coder_id copy_id
    # Assigned separately (not inline in printf) so a component_identity
    # failure — e.g. an empty DSL-source fingerprint set (#562) — actually
    # trips `set -e` in the caller, instead of silently hashing an empty
    # string into the stamp. `printf "%s" "$(cmd)"` does NOT propagate a
    # failing $(cmd) under set -e; a plain assignment does.
    kernel_id="$(component_identity hydra-kernel)" || return 1
    coder_id="$(component_identity "$coder_pkg")" || return 1
    copy_id="$(generator_coder_copy_identity "$coder_pkg")" || return 1
    printf 'kernel:%s\n'  "$kernel_id"
    printf 'coder:%s\n'   "$coder_id"
    printf 'coder-copy:%s\n' "$copy_id"
    printf 'runtime:%s\n' "$(runtime_identity "$lang")"
    printf 'driver:%s\n'  "$(driver_identity)"
}

# The 16-hex-digit stamp of generator_stamp_inputs output (passed as one string; command substitution has dropped
# its final newline, which is restored here so the hash covers exactly the lines printed).
generator_stamp_of_inputs() {
    printf '%s\n' "$1" | shasum -a 256 | awk '{print substr($1,1,16)}'
}

# Export the full generation-provenance environment (#413 / #523) for a
# target language, to be read by 'digest-check refresh' via
# Hydra.Digest.generationRecord. This is a SUPERSET of the old
# `export HYDRA_GENERATOR_STAMP=$(compute_generator_stamp <lang>)` line and
# REPLACES it at each assembler call site.
#
# Exports:
#   HYDRA_GENERATOR_STAMP          — the gating id (compute_generator_stamp)
#   HYDRA_GENERATION_MODE          — published | shim
#   HYDRA_GENERATION_HOST          — the target host language
#   HYDRA_GENERATION_HYDRA_VERSION — release version (published only; else empty)
#   HYDRA_GENERATION_REVISION      — <short-sha>[-dirty] (required for shim)
#   HYDRA_GENERATION_TIMESTAMP     — ISO-8601 UTC build time
#
# mode derivation: the gating stamp already branches published-vs-local inside
# component_identity (host:<pkg>:<ver> for a published host, a content hash
# otherwise). We reuse THAT SAME resolution for the kernel so mode agrees with
# what actually gates: a `host:` pin ⇒ published; anything else ⇒ shim. This
# keeps the informational gatherer honest without a second source of truth for
# the published/local seam (#413: "compute generatorId from a separate path
# than the informational gatherer, so they can't cross-contaminate" — the
# gating VALUE stays compute_generator_stamp; only the mode DISCRIMINATOR is
# read off component_identity here).
#
# Invariant enforced downstream in Haskell (generationRecord): shim ⇒ revision
# present. We always compute a revision, so a shim build is never left without
# one; publishing simply also records it (harmless, optional for published).
export_generation_env() {
    local lang="$1"
    export HYDRA_GENERATOR_STAMP HYDRA_GENERATOR_STAMP_INPUTS
    HYDRA_GENERATOR_STAMP_INPUTS="$(generator_stamp_inputs "$lang")"
    HYDRA_GENERATOR_STAMP="$(generator_stamp_of_inputs "$HYDRA_GENERATOR_STAMP_INPUTS")"

    # Resolve the kernel's identity the same way the stamp does. A published
    # host yields `host:hydra-kernel:<ver>`; anything else is a local content
    # hash ⇒ shim.
    local kernel_id
    kernel_id="$(component_identity hydra-kernel)"
    local mode host_version
    case "$kernel_id" in
        host:hydra-kernel:*)
            mode="published"
            host_version="${kernel_id#host:hydra-kernel:}"
            ;;
        *)
            mode="shim"
            host_version=""
            ;;
    esac

    # Working-tree revision: <short-sha>, plus -dirty when there are uncommitted
    # changes to TRACKED files. This is the shim's only precise identity (#523).
    # Computed even for published mode (harmless, optional there).
    #
    # Dirtiness is scoped with `git diff --quiet HEAD` (tracked modifications,
    # staged + unstaged) rather than `git status --porcelain` (which also counts
    # UNTRACKED files). That distinction is load-bearing: every real assembly
    # writes untracked dist/** artifacts, so a whole-tree porcelain check would
    # stamp EVERY build — including a clean release build — as "-dirty", which is
    # exactly the provenance lie #523 exists to prevent. Only a genuine edit to a
    # committed source file should downgrade a build to dirty.
    local revision=""
    local short_sha
    short_sha="$(git -C "$HYDRA_ROOT_DIR" rev-parse --short HEAD 2>/dev/null || true)"
    if [ -n "$short_sha" ]; then
        revision="$short_sha"
        if ! git -C "$HYDRA_ROOT_DIR" diff --quiet HEAD 2>/dev/null; then
            revision="$revision-dirty"
        fi
    fi

    export HYDRA_GENERATION_MODE="$mode"
    export HYDRA_GENERATION_HOST="$lang"
    export HYDRA_GENERATION_HYDRA_VERSION="$host_version"
    export HYDRA_GENERATION_REVISION="$revision"
    export HYDRA_GENERATION_TIMESTAMP="$(date -u +%Y-%m-%dT%H:%M:%SZ)"
}

# Identity of the Haskell generation DRIVER — the bootstrap-from-json exec plus the
# generation orchestrator modules it links against (Hydra.Generation, Hydra.ExtGeneration,
# Hydra.PackageRouting). This single Haskell binary emits EVERY target language, so a change
# to its emission logic (e.g. #473 Step 0: the hydra.lib.* lib pass, the hydra.<lang>.lib.*
# redirect transform, lowerPrimitiveDefinitions) changes generated output for the SAME input
# JSON. The per-package input digest is keyed only on the input JSON hash, so without this
# component such a change would NOT invalidate any output digest, and warm builds (surviving
# gitignored digests, e.g. after a pull) would cache-skip regeneration and ship the
# pre-change layout — silently breaking self-host. Included for ALL targets, since the driver
# is target-independent. (#473)
# #559 Bug C fix: fingerprint the driver source of the ACTIVE generator host, resolved
# from config the same way run_layer1_transform resolves it (GENERATOR_HOST override, else
# generators.default). Previously this hardcoded the Haskell driver's sources unconditionally,
# so once the default generator flipped to Java a change to the Java driver's emission logic
# would NOT invalidate the stamp — warm builds could ship pre-change output (a cache-correctness
# bug). The per-host driver source set is consumer config (generators.hosts.<host>.driverSources),
# so no host name is hardcoded here. Each entry may be a file or a directory (recursively hashed).
driver_identity() {
    local gen_host driver_json
    gen_host="${GENERATOR_HOST:-$(generator_config '.default')}"
    if [ -z "$gen_host" ]; then
        echo "driver_identity: no GENERATOR_HOST and no generators.default in hydra.json" >&2
        return 1
    fi
    # The generator-driver source set for this host, one path per line.
    local -a sources=()
    while IFS= read -r src; do
        [ -n "$src" ] && sources+=("$src")
    done < <(jq -r "(.generators.hosts[\"$gen_host\"].driverSources // [])[]" "$HYDRA_ROOT_DIR/hydra.json" 2>/dev/null)
    if [ "${#sources[@]}" -eq 0 ]; then
        echo "driver_identity: no generators.hosts.$gen_host.driverSources in hydra.json" >&2
        return 1
    fi
    {
        local src abs
        for src in "${sources[@]}"; do
            abs="$HYDRA_ROOT_DIR/$src"
            if [ -d "$abs" ]; then
                find "$abs" -type f 2>/dev/null | LC_ALL=C sort | xargs cat 2>/dev/null
            else
                cat "$abs" 2>/dev/null
            fi
        done
    } | shasum -a 256 | awk '{print $1}'
}

# Identity of a Hydra package, used as a component of the per-target generator
# stamp. Two modes:
#
#   1. Published-host mode (#347/#370): when <pkg> resolves to a published-host
#      version via hydra.json (hostVersion, or a per-host hostOverrides
#      entry), the identity is the version string `host:<pkg>:<ver>`. In this
#      mode the build is conceptually depending on the published artifact, so
#      local source edits to <pkg> do NOT change its identity — the cache stays
#      warm until the pinned version bumps. That is the #370 speed property
#      ("don't rebuild on every comment tweak"). The per-package resolution
#      lives in bin/lib/hydra-packages.py (`host-version`), keyed off the
#      PUBLISHED_HOSTS allowlist there.
#
#   2. Local-source mode (the migration shim): when <pkg> is NOT a consumed
#      published host, fall back to a hash of every DSL source file under
#      packages/<pkg>/src/main/<lang>/, where <lang> is <pkg>'s package.json
#      `sourceLanguage` field (bin/lib/hydra-packages.py `source-language`;
#      defaults to "haskell" if absent). This transitively covers the
#      package's DSL sources, manifests, and (for the kernel) all the
#      json/encode/decode modules previously fingerprinted by
#      Hydra.Digest.encoderId (now retired). A source edit invalidates the
#      stamp, exactly as before publishing.
#
#      Deriving <lang> from the manifest (rather than a hardcoded bash map)
#      is deliberate (#562): a hardcoded list rots silently when a package's
#      DSL sources move languages (exactly what happened here — src/main/
#      haskell/ was hardcoded and stopped matching anything for the four
#      packages host-natived by #346/#509). The manifest field is the
#      single source of truth package.json already declares; there is no
#      second list to fall out of sync with it. If a future package's
#      sourceLanguage is ever wrong, the loud failure below (empty
#      fingerprint set) surfaces it immediately instead of silently
#      returning a constant identity.
#
# This is the swap point #347 wired and #370 builds on. Single function;
# callers (compute_generator_stamp) don't need updating.
component_identity() {
    local pkg="$1"
    local ver
    if ver=$("$HYDRA_ROOT_DIR/bin/lib/hydra-packages.py" host-version "$pkg" 2>/dev/null) \
            && [ -n "$ver" ]; then
        printf 'host:%s:%s' "$pkg" "$ver"
        return
    fi
    local lang
    lang=$("$HYDRA_ROOT_DIR/bin/lib/hydra-packages.py" source-language "$pkg")
    # #559: source-file extension is consumer config (languages.<lang>.sourceExtension), not a
    # hardcoded case — a host authoring DSL in a novel source-language declares its extension there.
    local ext
    ext="$(language_config "$lang" sourceExtension)"
    local src_dir="$HYDRA_ROOT_DIR/packages/$pkg/src/main/$lang"
    if [ ! -d "$src_dir" ]; then
        # A missing source dir on the local-source fallback path is ALWAYS a
        # bug — either <pkg> doesn't really exist, or sourceLanguage names
        # the wrong tree. This used to return the constant sentinel
        # "missing:$pkg" here, which is the ORIGINAL #562 failure mode: a
        # future host-native package (or a manifest edited to the wrong
        # language) would silently get a fingerprint that never changes,
        # exactly like hydra-java/hydra-python did before this fix. Every
        # registered package today has either a published-host resolution
        # above or a real src/main/<sourceLanguage>/ dir (verified while
        # fixing #562); there is no legitimate case that reaches here, so
        # failing loudly is safe and is the whole point of the fix.
        echo "component_identity: $pkg has no src/main/$lang/ (sourceLanguage=$lang) — missing package or wrong sourceLanguage?" >&2
        return 1
    fi
    local files
    files=$(find "$src_dir" -type f -name "*.$ext" 2>/dev/null | LC_ALL=C sort)
    if [ -z "$files" ]; then
        # An existing source dir with zero matching files is the same bug
        # one level in — either sourceLanguage names the wrong language for
        # this tree, or the tree emptied out. Fail loudly rather than
        # silently returning a constant (empty-hash) identity that would
        # mask every future edit (#562).
        echo "component_identity: $pkg has $src_dir but no *.$ext files — sourceLanguage mismatch?" >&2
        return 1
    fi
    printf '%s\n' "$files" | xargs cat 2>/dev/null | shasum -a 256 | awk '{print $1}'
}

# Identity of a host's hand-written runtime support — the code under
# heads/<lang>/src/main/ that the generator depends on but isn't part of
# any packages/<pkg>/. For Haskell, this is the orchestrator code
# (Hydra.Generation, Hydra.PackageRouting, etc.) that the bootstrap-from-json
# binary links against. For other hosts, it's the runtime classes / modules
# the generated code depends on at compile time (the digest pipeline doesn't
# read these to make decisions, but a change to them invalidates the
# downstream output because consumers' compiled artifacts would differ).
#
# Lisp special case: dialects share heads/lisp/bin/common.sh assembler
# logic plus per-dialect heads/lisp/<dialect>/src/main/ runtime trees.
runtime_identity() {
    local lang="$1"
    # #559: the runtime dir is consumer config (languages.<lang>.runtimeDir), not a hardcoded lisp
    # case — lisp dialects declare the SHARED "heads/lisp" as data; a non-lisp host declares its own
    # "heads/<lang>". The hash walk below is generic over that dir: it captures the shared assembler
    # helper (bin/common.sh, present for the lisp shared tree, absent otherwise), every src/main file
    # (one tree for a single host, per-dialect trees under the shared lisp dir), and every
    # assemble-distribution.sh (one per host, or one per dialect under the shared dir). Uniform across
    # the shared-runtime and per-host layouts, so adding a host with a shared or private runtime dir is
    # a config edit, not a new branch here.
    local runtime_dir
    runtime_dir="$(language_config "$lang" runtimeDir)"
    local root="$HYDRA_ROOT_DIR/$runtime_dir"
    {
        [ -f "$root/bin/common.sh" ] && cat "$root/bin/common.sh"
        find "$root" -path '*/src/main/*' -type f 2>/dev/null \
            | LC_ALL=C sort | xargs cat 2>/dev/null
        find "$root" -name 'assemble-distribution.sh' -type f 2>/dev/null \
            | LC_ALL=C sort | xargs cat 2>/dev/null
    } | shasum -a 256 | awk '{print $1}'
}

# Make sure the on-disk input digest reflects the current dist/json content (#839).
# The input digest is a gitignored build cache under dist/json/<pkg>/build/<set>/,
# so git operations (rebase, merge, checkout, pull) change the tracked sources
# without touching it; a stale digest would still match the recorded output digest
# and the assembler would wrongly report "unchanged".
# A digest that is already current is NEVER rewritten: Phase 1's writers record a
# richer shape (DSL/encode/decode keys, Merkle namespace hashes, the test-inference
# universe hash) that the Haskell-side caches compare exactly, and the bash writer
# cannot reproduce it. Only a digest that is genuinely out of date is replaced
# (by `digest.sh refresh-input`), which Phase 1 would have had to rewrite anyway.
# No-op when the path is not of the form <root>/<pkg>/build/<set>/digest.json.
_assemble_input_digest_parts() {   # sets pkg, root, set_name; returns 1 if the path is not recognized
    local set_dir pkg_dir
    set_dir="$(dirname "$1")"                     # <root>/<pkg>/build/<set>
    set_name="$(basename "$set_dir")"
    pkg_dir="$(dirname "$(dirname "$set_dir")")"  # <root>/<pkg>
    [ "$(basename "$(dirname "$set_dir")")" = "build" ] || return 1
    case "$set_name" in main|test) ;; *) return 1 ;; esac
    pkg="$(basename "$pkg_dir")"
    root="$(dirname "$pkg_dir")"
}

# Predicate: is the input digest consistent with dist/json? True for unrecognized paths.
assemble_input_digest_current() {
    local pkg root set_name
    [ -f "$1" ] || return 0
    _assemble_input_digest_parts "$1" || return 0
    "$HYDRA_ROOT_DIR/bin/digest.sh" input-current \
        --package "$pkg" --dist-json-root "$root" --source-set "$set_name"
}

assemble_refresh_input_digest() {
    local input_digest="$1" pkg root set_name
    [ -f "$input_digest" ] || return 0
    _assemble_input_digest_parts "$input_digest" || return 0
    if ! "$HYDRA_ROOT_DIR/bin/digest.sh" input-current \
            --package "$pkg" --dist-json-root "$root" --source-set "$set_name"; then
        echo "  assemble: input digest for $pkg/$set_name is stale vs dist/json; refreshing (#839)" >&2
        "$HYDRA_ROOT_DIR/bin/digest.sh" refresh-input --json-only \
            --package "$pkg" --dist-json-root "$root" --source-set "$set_name" >&2
    fi
}

# Predicate: is the per-source-set output up to date with respect to its
# input digest? Returns 0 (fresh — skip the rebuild) or non-zero (not
# fresh — do the rebuild). Always called as an `if` condition, never bare,
# so returning non-zero here does not trip the caller's `set -e`.
#
# `digest.sh fresh` already handles a missing input or output digest itself,
# printing a "cache miss" line and exiting 1, so the shell-side `[ -f ]`
# pre-checks are an optimization (skip the invocation when there is provably
# nothing to compare), not the source of truth. No `2>/dev/null` suppression:
# digest.sh's own diagnostic ("input digest unreadable", "generator stamp
# mismatch", etc.) is exactly the cause-naming output #414 wants preserved.
#
# #416 host-independence: this is the promoted pure-bash executor (bin/digest.sh),
# replacing `stack exec digest-check -- fresh`. The freshness gate no longer drags
# a Haskell toolchain. bin/test-digest-conformance.sh asserts bash ≡ digest-check.
#
# Note: `digest.sh fresh` emits only 0 (hit) or 1 (miss); any fault also exits
# non-zero, so it is conservatively treated as a miss (rebuild) rather than
# swallowed as a hit — the safe direction.
assemble_check_fresh() {
    local input_digest="$1" output_dir="$2" output_digest="$3" keep_manifest="${4:-}"
    # Refresh a stale input digest first, even when there is no output digest yet, so a cold
    # first build is stamped against current content (#839).
    assemble_refresh_input_digest "$input_digest"
    # First-build / missing-artifact fast path: provably not fresh.
    if [ ! -f "$input_digest" ] || [ ! -f "$output_digest" ]; then
        return 1
    fi
    # Pass the keep-paths manifest (hand-written overlay files copied into the
    # output dir by copy-overlay.sh) so the #393 orphan reconcile inside `fresh`
    # does not delete them — they are not in the recorded output digest. (#511)
    # NOTE: bash 3.2 (still the macOS system bash) treats "${arr[@]}" on an EMPTY
    # array as an unbound variable under `set -u`, so the expansion must be guarded
    # rather than written inline — otherwise every caller that passes no manifest
    # (or an empty one) dies with "keep_args[@]: unbound variable". Linux's bash
    # 4.4+ special-cases this, so an unguarded form passes there and fails only on
    # macOS — the same environment asymmetry that has bitten this repo before.
    local keep_args=()
    if [ -n "$keep_manifest" ] && [ -f "$keep_manifest" ]; then
        keep_args=(--keep-paths-from "$keep_manifest")
    fi
    "$HYDRA_ROOT_DIR/bin/digest.sh" fresh \
        --inputs "$input_digest" \
        --output-dir "$output_dir" \
        --output-digest "$output_digest" \
        ${keep_args[@]+"${keep_args[@]}"}
}

# Read-only freshness probe (#797): like assemble_check_fresh, but for a caller
# that wants to know "is this fresh?" WITHOUT the #393 orphan reconcile — which
# deletes any on-disk file under output_dir that it doesn't recognize as either
# a recorded output or a keep-paths manifest entry. A probe with no (or a
# just-approximated) keep manifest must not trigger that side effect merely by
# asking the question; the real assembler's own assemble_check_fresh call still
# performs the full reconcile when it actually runs. See sync.sh's #773
# fast-path warm-check, which must probe hydra-build's freshness on every sync
# regardless of whether this run will ever reach the real assembler.
assemble_check_fresh_readonly() {
    local input_digest="$1" output_dir="$2" output_digest="$3"
    if [ ! -f "$input_digest" ] || [ ! -f "$output_digest" ]; then
        return 1
    fi
    # A probe must not mutate: a stale input digest simply means "not fresh" (#839).
    assemble_input_digest_current "$input_digest" || return 1
    "$HYDRA_ROOT_DIR/bin/digest.sh" fresh \
        --inputs "$input_digest" \
        --output-dir "$output_dir" \
        --output-digest "$output_digest" \
        --check-only
}

# The generator stamp covers the generating host's coder copy and driver, and the output digest does not record
# which host that was. A read-only probe that missed on a stamp mismatch can ask whether the output is fresh under
# another configured generator host (e.g. GENERATOR_HOST=haskell, which CI's haskell job and
# bootstrapSeedHostByTarget use): such an output is just as valid (#841). Prints the matching host; exit 1 if none.
# Each try runs in a subshell, so the caller's generation environment is untouched.
assemble_fresh_under_other_generator() {
    local lang="$1" input_digest="$2" output_dir="$3" output_digest="$4" current gen
    current="${GENERATOR_HOST:-$(generator_config '.default')}"
    for gen in $(jq -r '.generators.hosts | keys[]' "$HYDRA_ROOT_DIR/hydra.json"); do
        [ "$gen" = "$current" ] && continue
        if ( export GENERATOR_HOST="$gen"
             export_generation_env "$lang" >/dev/null 2>&1 \
               && assemble_check_fresh_readonly "$input_digest" "$output_dir" "$output_digest" >/dev/null 2>&1 ); then
            printf '%s' "$gen"
            return 0
        fi
    done
    return 1
}

# Write the per-source-set output digest after a (re)generation. Called in
# statement position immediately after the modules were generated, so the
# input digest MUST exist here — generation just consumed it. A missing
# input digest at this point is a pipeline inconsistency, not a routine
# condition: under `set -e` the old `[ -f X ] && (...)` guard turned that
# into a silent script death (the "Phase 2 silent exit" pitfall), aborting
# the assembler with no error and skipping every remaining package. Make
# it a loud, named error instead.
assemble_refresh_digest() {
    local input_digest="$1" output_dir="$2" output_digest="$3"
    if [ ! -f "$input_digest" ]; then
        echo "ERROR: assemble_refresh_digest: input digest not found: $input_digest" >&2
        echo "       Cannot write output digest $output_digest without it." >&2
        echo "       This indicates a missing or stale build artifact upstream;" >&2
        echo "       regenerate the per-package JSON / input digest before assembling." >&2
        return 1
    fi
    # #416 host-independence: promoted pure-bash executor (bin/digest.sh),
    # replacing `stack exec digest-check -- refresh`. Recording the output
    # digest no longer needs a Haskell toolchain.
    "$HYDRA_ROOT_DIR/bin/digest.sh" refresh \
        --inputs "$input_digest" \
        --output-dir "$output_dir" \
        --output-digest "$output_digest"
}

# #559: the generator/host set is CONSUMER CONFIGURATION, external to published hydra-build.
# It lives in the consumer's hydra.json-style config file under the "generators" section:
#   "generators": {
#     "default": "<host>",             # host used when GENERATOR_HOST is unset
#     "bootstrapSeedHost": "<host>",   # non-circular seed host for the self-referential
#                                      #   hydra-build package (see circular-seed note below)
#     "hosts": { "<host>": {"transform": "<path to transform-json-to-target.sh>"}, ... }
#   }
# The dispatch below folds generically over this data: it names NO host in logic, reads the
# transform binary path for whatever host the config declares, and invokes it. Adding a new
# generator host is a CONFIG edit (a "generators.hosts.<host>" entry + its transform binary) —
# ZERO edits to this shipped build logic. A downstream (non-Hydra) consumer of the build system
# supplies its own such config file, consumed by this same reader (#416 host-independence,
# external-consumer dimension; #559 closure criterion).

# generator_config <jq-filter> [default] — read a value from the hydra.json "generators" section.
# Returns the default (or empty) if the key is absent. jq is the config reader (Design-D: pure
# data read, no host toolchain).
generator_config() {
    local filter="$1"
    local fallback="${2:-}"
    local val
    val="$(jq -r "(.generators${filter}) // empty" "$HYDRA_ROOT_DIR/hydra.json" 2>/dev/null)"
    if [ -n "$val" ]; then printf '%s' "$val"; else printf '%s' "$fallback"; fi
}

# #559: per-language build data (source extension, coder package, runtime dir) is CONSUMER CONFIG,
# external to published hydra-build — the hydra.json "languages" section keyed by language name.
# language_config <lang> <field> reads .languages.<lang>.<field>, fail-loud if absent (adding a host
# with a novel source-language / shared coder pkg / shared runtime dir is a config edit — a
# "languages.<lang>" entry — with ZERO edits to this build logic). Lisp dialects share coderPackage
# "hydra-lisp" and runtimeDir "heads/lisp" as DATA, not a hardcoded case.
language_config() {
    local lang="$1" field="$2" val
    val="$(jq -r "(.languages[\"$lang\"].$field) // empty" "$HYDRA_ROOT_DIR/hydra.json" 2>/dev/null)"
    if [ -z "$val" ]; then
        echo "language_config: no languages.$lang.$field in hydra.json (unregistered language '$lang')" >&2
        return 1
    fi
    printf '%s' "$val"
}

# #459 circular-seed guard, now data-driven via generators.bootstrapSeedHost: the Java generator's
# local headsExtras build compiles hydra.build.* from dist/java/hydra-build/src, so generating
# `hydra-build` with it is circular (for ANY target: heal_java_python_native also routes
# python/hydra-build through the Java generator). hydra-build is the SOLE self-referential seed. The
# config declares a bootstrapSeedHost, a non-circular generator, and optionally a per-target override in
# bootstrapSeedHostByTarget; this function routes hydra-build's generation through it regardless of
# GENERATOR_HOST, and keeps the configured default's speed win for every other package. No host name is
# hardcoded: the seed host is whatever the consumer config declares. Hydra's own config (#672) seeds
# through the published Java target-driver, which takes hydra.build.* from the published hydra-build jar
# (heads/java/bin/transform-json-to-target-published.sh), and keeps the Haskell generator only for the
# Haskell target, whose sync builds the Haskell head anyway.
#
# GENERATOR_HOST remains a per-invocation override (read fresh each call), so a caller may run one
# package via one host and another via another in the same sync.sh pass. When unset, the configured
# generators.default is used. Both generator scripts share the identical CLI contract
# (transform-json-to-target.sh: <target> <pkg> [main|test] [OPTIONS]).
#
# Usage: run_layer1_transform <target> <pkg> [main|test] [OPTIONS...]
run_layer1_transform() {
    local target="$1"
    local pkg="${2:-}"
    local default_host seed_host effective_host transform_bin
    default_host="$(generator_config '.default')"
    if [ -z "$default_host" ]; then
        echo "run_layer1_transform: no generators.default in hydra.json" >&2
        return 1
    fi
    effective_host="${GENERATOR_HOST:-$default_host}"
    # Route the self-referential hydra-build seed through the configured non-circular seed host: the
    # per-target entry in bootstrapSeedHostByTarget if there is one, else bootstrapSeedHost.
    seed_host="$(generator_config ".bootstrapSeedHostByTarget[\"$target\"]")"
    [ -n "$seed_host" ] || seed_host="$(generator_config '.bootstrapSeedHost')"
    if [ -n "$seed_host" ] && [ "$pkg" = "hydra-build" ] && [ "$effective_host" != "$seed_host" ]; then
        echo "run_layer1_transform: seeding $target/hydra-build via '$seed_host' generator (config bootstrapSeedHost, #459 circular-seed guard)" >&2
        effective_host="$seed_host"
    fi
    transform_bin="$(generator_config ".hosts[\"$effective_host\"].transform")"
    if [ -z "$transform_bin" ]; then
        echo "run_layer1_transform: no generators.hosts.$effective_host.transform in hydra.json (unknown generator host '$effective_host')" >&2
        return 1
    fi
    "$HYDRA_ROOT_DIR/$transform_bin" "$@"
}

# Print the package list emitted by a Layer 2 batch assembler — i.e.
# the set of packages that `bootstrap-from-json --all-packages
# --include-coders` produces output for, regardless of target language.
# This is PUBLISHED_HOSTS (bin/lib/hydra-packages.py) — the packages that have
# a published host artifact and participate in the #370 consume-vs-local gate:
# hydra-kernel, hydra-haskell, hydra-java, hydra-jvm, hydra-python,
# hydra-scala, hydra-lisp, hydra-typescript.
#
# It does NOT include the ext / ext-demo packages (hydra-pg, hydra-rdf,
# hydra-rocq, hydra-wasm, hydra-ext) — those are auto-loaded only when
# explicitly named via --package <pkg>, so they go through the per-package
# assemble-distribution.sh path instead. (hydra-go is loaded as a coder for
# the universe but not emitted here — it has no publishable JVM artifact.)
# See heads/haskell/src/exec/bootstrap-from-json/Main.hs around
# "--all-packages alone does NOT auto-load these" for the executable
# side of the same contract.
#
# Used by Layer 2 batch assemblers to drive per-package post-processing
# and digest refresh from the registry rather than by walking dist/.
#
# Usage: batch_emit_packages
batch_emit_packages() {
    "$HYDRA_ROOT_DIR/bin/lib/hydra-packages.py" published-hosts
}
