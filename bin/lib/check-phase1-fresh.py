#!/usr/bin/env python3
"""Shell-level freshness check for sync.sh Phase 1.

Compares a recorded hash of every input that affects Phase 1's outputs
(DSL sources + hand-written runtime + test infra + Stack/package config)
against the current state.

Inputs hashed:
  - packages/*/src/main/haskell/Hydra/Sources/**.hs           (Haskell DSL sources)
  - packages/*/src/{main,test}/hydra/**.hydra                 (textual sources, #837/#672)
  - packages/*/package.json                                   (textualSources, dependencies)
  - packages/hydra-java/src/main/java/hydra/sources/**/*.java (Java DSL sources, #344)
  - packages/hydra-jvm/src/main/java/hydra/sources/**/*.java  (JVM DSL sources, #509)
  - packages/hydra-python/src/main/python/hydra/sources/**/*.py (Python DSL sources, #344)
  - packages/hydra-scala/src/main/scala/hydra/sources/**/*.scala (Scala DSL sources, #509)
  - heads/haskell/src/main/haskell/**.hs                      (hand-written runtime)
  - heads/haskell/src/test/haskell/**.hs                      (hand-written test infra)
  - heads/haskell/src/exec/**/*.hs                            (executables: transform-haskell-dsl-to-json, etc.)
  - heads/haskell/package.yaml                                (build config)
  - heads/haskell/stack.yaml                                  (build config)
  - heads/haskell/bin/sync-haskell.sh                         (the runner itself)
  - overlay/haskell/*/src/main/haskell/**.hs                  (hand-written overlay source, #757;
                                                                copied onto dist/haskell/ by
                                                                overlay-kernel-runtime.sh before
                                                                Phase 0's stack build)
  - overlay/haskell/hydra-kernel/src/test/haskell/**.hs       (overlay test bridge, #757)

Exit 0 if the current hash matches the recorded one in
heads/haskell/.stack-work/phase1-input-cache.txt — every Phase 1
artifact (JSON kernel, Haskell kernel, hydra-test result) is
guaranteed unchanged. Exit 1 otherwise (cache miss / no record).

A second record, heads/haskell/.stack-work/phase1-generated-cache.txt, is
stamped after any successful Phase 1, including a --no-tests run (#841): it
guarantees the generated artifacts (JSON kernel, Haskell kernel) but not a
passing hydra-test. --generated accepts either record, for callers that need
only the generated artifacts (bin/sync.sh --no-tests, bin/lib/check-dist-fresh.sh).
--record stamps both records; --record-generated stamps only the second.

Sub-second on a populated tree.

Usage: check-phase1-fresh.py <hydra-root> [--generated | --record | --record-generated]
"""
import hashlib
import sys
from pathlib import Path

CACHE_FILE_REL = "heads/haskell/.stack-work/phase1-input-cache.txt"
GENERATED_CACHE_FILE_REL = "heads/haskell/.stack-work/phase1-generated-cache.txt"


def hash_file(path: Path) -> str:
    h = hashlib.sha256()
    try:
        with open(path, 'rb') as f:
            for chunk in iter(lambda: f.read(65536), b''):
                h.update(chunk)
    except OSError:
        return "MISSING"
    return h.hexdigest()


def hash_committed(hydra_root: Path, rel: str) -> str:
    """SHA-256 of the COMMITTED (HEAD) form of a tracked file.

    #370: heads/haskell/{package.yaml,stack.yaml} are transiently rewritten into
    published-host mode during a sync (generate-head-haskell-build.py) and restored
    after. Their committed form is the mode-invariant local-mode source of truth.
    Hashing the committed form keeps the Phase-1 freshness stamp stable across host
    modes — a published-mode rewrite must not poison the cache, since the host
    produces byte-identical DSL→JSON output regardless of where its kernel came
    from. Falls back to the working-tree file if git is unavailable."""
    import subprocess
    r = subprocess.run(
        ["git", "-C", str(hydra_root), "show", f"HEAD:{rel}"],
        capture_output=True)
    if r.returncode != 0:
        return hash_file(hydra_root / rel)
    return hashlib.sha256(r.stdout).hexdigest()


def collect_inputs(hydra_root: Path) -> list:
    """Return a sorted list of (relpath, sha256) covering every Phase 1
    input. Determinism matters — bytes-on-disk reproducibility is the
    contract."""
    paths = set()
    packages = hydra_root / "packages"
    if packages.is_dir():
        for pkg in packages.iterdir():
            sources = pkg / "src" / "main" / "haskell" / "Hydra" / "Sources"
            if sources.is_dir():
                for hs in sources.rglob("*.hs"):
                    paths.add(hs)
            # #672: textual .hydra sources (#837) and package.json (textualSources, dependencies)
            # are Phase 1 inputs too; without them a .hydra-only edit reported "every input clean".
            for src_set in ("main", "test"):
                hydra_dir = pkg / "src" / src_set / "hydra"
                if hydra_dir.is_dir():
                    for hy in hydra_dir.rglob("*.hydra"):
                        paths.add(hy)
            manifest = pkg / "package.json"
            if manifest.is_file():
                paths.add(manifest)
    # Host-native DSL source trees (#344, #509). The Java, Python, Scala, and
    # JVM coders are now authored host-native, so edits there change Phase 1
    # outputs even though no .hs file moved. This list previously omitted
    # hydra-scala/hydra-jvm even after their sources went host-native (#509) —
    # the same blind spot as #562's component_identity bug, folded into that
    # fix. Add future host-native trees here when they exist.
    host_native_dsl_dirs = (
        ("hydra-java", "src/main/java/hydra/sources", "*.java"),
        ("hydra-jvm", "src/main/java/hydra/sources", "*.java"),
        ("hydra-python", "src/main/python/hydra/sources", "*.py"),
        ("hydra-scala", "src/main/scala/hydra/sources", "*.scala"),
    )
    for pkg_name, subdir, glob in host_native_dsl_dirs:
        d = packages / pkg_name / subdir if packages.is_dir() else None
        if d is not None and d.is_dir():
            for src in d.rglob(glob):
                paths.add(src)
    heads_haskell = hydra_root / "heads" / "haskell"
    for sub in ("src/main/haskell", "src/test/haskell", "src/exec"):
        d = heads_haskell / sub
        if d.is_dir():
            for hs in d.rglob("*.hs"):
                paths.add(hs)
    runner = heads_haskell / "bin" / "sync-haskell.sh"
    if runner.is_file():
        paths.add(runner)
    # #757: overlay/haskell/** is hand-written source that overlay-kernel-runtime.sh
    # copies onto dist/haskell/ BEFORE Phase 0's stack build (and again after Phase 1
    # Step 4's --prune-stale regen) — it is a real compiled input to `stack test`, not
    # just documentation. Mirror overlay-kernel-runtime.sh's own traversal: every
    # overlay/haskell/<pkg>/src/main/haskell/** tree (hydra-kernel, hydra, hydra-pg,
    # hydra-typescript, and any future package overlay), plus hydra-kernel's dedicated
    # src/test/haskell/** test bridge.
    overlay_haskell = hydra_root / "overlay" / "haskell"
    if overlay_haskell.is_dir():
        for pkg_dir in overlay_haskell.iterdir():
            main_src = pkg_dir / "src" / "main" / "haskell"
            if main_src.is_dir():
                for hs in main_src.rglob("*.hs"):
                    paths.add(hs)
        kernel_test_src = overlay_haskell / "hydra-kernel" / "src" / "test" / "haskell"
        if kernel_test_src.is_dir():
            for hs in kernel_test_src.rglob("*.hs"):
                paths.add(hs)
    result = [(str(p.relative_to(hydra_root)), hash_file(p)) for p in paths]
    # #370: hash the COMMITTED (mode-invariant) form of the head build files so a
    # transient published-host rewrite doesn't poison the Phase-1 cache.
    for cfg in ("heads/haskell/package.yaml", "heads/haskell/stack.yaml"):
        result.append((cfg, hash_committed(hydra_root, cfg)))
    return sorted(result)


def hash_inputs(hydra_root: Path) -> str:
    """Single hash over every input."""
    h = hashlib.sha256()
    for rel, content_hash in collect_inputs(hydra_root):
        h.update(rel.encode('utf-8'))
        h.update(b'\0')
        h.update(content_hash.encode('utf-8'))
        h.update(b'\n')
    return h.hexdigest()


def main() -> int:
    if len(sys.argv) < 2:
        print(f"Usage: {sys.argv[0]} <hydra-root> [--generated | --record | --record-generated]", file=sys.stderr)
        return 2
    hydra_root = Path(sys.argv[1]).resolve()
    flags = sys.argv[2:]

    current = hash_inputs(hydra_root)

    if "--record" in flags or "--record-generated" in flags:
        targets = [GENERATED_CACHE_FILE_REL]
        if "--record" in flags:
            targets.append(CACHE_FILE_REL)
        for rel in targets:
            path = hydra_root / rel
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(current + "\n")
        return 0

    candidates = [CACHE_FILE_REL]
    if "--generated" in flags:
        candidates.append(GENERATED_CACHE_FILE_REL)
    records = [(hydra_root / rel).read_text().strip() for rel in candidates if (hydra_root / rel).is_file()]
    if not records:
        print("  phase1-fresh: no recorded hash; cache miss", file=sys.stderr)
        return 1
    if current not in records:
        print("  phase1-fresh: input hash changed; cache miss", file=sys.stderr)
        return 1
    print("  phase1-fresh: every Phase 1 input clean; skipping Phase 1",
          file=sys.stderr)
    return 0


if __name__ == "__main__":
    sys.exit(main())
