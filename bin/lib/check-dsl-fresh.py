#!/usr/bin/env python3
"""Shell-level freshness check for sync.sh Phase 1.

Reads dist/json/build/digest.json (the universe-wide digest written
by writeModulesJsonPackageSplit) and compares its recorded hashes
against the current SHA-256 of every DSL source file under
packages/*/src/main/haskell/Hydra/Sources/ and, for hydraSource:<ns>
entries (#837), every textual source under packages/*/src/main/hydra/.
Reads the current moduleHashes shape and the older 'hashes' shape;
before #841 it read only the older one, so it always missed.

Exit 0 if every recorded namespace's source file content-matches AND
no DSL source has been added/removed (count parity). Exit 1 otherwise.

This is a sub-second check that lets bin/sync.sh skip Phase 1 (which
even on a Hydra-side cache hit costs 30+ seconds of Haskell startup)
when nothing has actually changed.

Falls back to exit 1 (cache miss) on any error: missing digest file,
missing packages dir, malformed digest, etc. Caller never reads
stdout; only exit code matters. Stderr is for diagnostics.
"""
import hashlib
import json
import re
import sys
from pathlib import Path

# Three namespace declaration idioms appear across the source tree:
#   1. Top-level `ns = ModuleName "..."` (kernel + most term-level sources).
#   2. Inline `moduleName = (ModuleName "...")` inside a Module record
#      (~half of non-kernel sources, e.g. hydra-pg, hydra-ext, hydra-python).
#   3. Indented `ns = ModuleName "..."` inside a where clause
#      (e.g. packages/hydra-haskell/.../Sources/Haskell/Coder.hs).
# Mirrors Hydra.Digest.extractNs in heads/haskell/src/main/haskell/Hydra/Digest.hs.
NAMESPACE_RE_TOPLEVEL = re.compile(r'^\s*ns\s*=\s*ModuleName\s*"([^"]+)"', re.MULTILINE)
NAMESPACE_RE_INLINE = re.compile(r'moduleName\s*=\s*.?ModuleName\s*"([^"]+)"')
# Native-authored coder sources (#344/#346): Java `ModuleName NS = new ModuleName("...")`,
# Python `^_?NS = ModuleName("...")`. Mirrors Hydra.Digest.extractNativeNs.
NAMESPACE_RE_JAVA = re.compile(r'ModuleName NS = new ModuleName\("([^"]+)"\)')
NAMESPACE_RE_PYTHON = re.compile(r'^_?NS = ModuleName\("([^"]+)"\)', re.MULTILINE)
# A textual .hydra source declares `module <name>` at column 0 (#837). Mirrors
# Hydra.Digest.discoverHydraSourceFiles.
HYDRA_MODULE_RE = re.compile(r'^module\s+([A-Za-z0-9_.]+)', re.MULTILINE)
# Digest key prefix of a module's .hydra source hash (Hydra.Digest.hydraSourceKeyPrefix).
HYDRA_SOURCE_PREFIX = "hydraSource:"


def hash_file(path: Path) -> str:
    h = hashlib.sha256()
    with open(path, 'rb') as f:
        for chunk in iter(lambda: f.read(65536), b''):
            h.update(chunk)
    return h.hexdigest()


def discover_namespaces(packages_root: Path) -> dict:
    """Walk packages/*/src/main/haskell/Hydra/Sources/ and return a
    namespace → file path map, then add the native java/python coder sources.
    Mirrors Hydra.Digest.discoverModuleNameFiles."""
    out = {}
    if not packages_root.is_dir():
        return out
    for pkg in sorted(packages_root.iterdir()):
        sources_dir = pkg / "src" / "main" / "haskell" / "Hydra" / "Sources"
        if not sources_dir.is_dir():
            continue
        for hs in sources_dir.rglob("*.hs"):
            try:
                content = hs.read_text(errors='replace')
            except OSError:
                continue
            m = NAMESPACE_RE_TOPLEVEL.search(content) or NAMESPACE_RE_INLINE.search(content)
            if m:
                out[m.group(1)] = str(hs)
    # Native java/python sources win over a Haskell DSL source of the same namespace,
    # as in Hydra.Digest.discoverModuleNameFiles.
    for pkg in sorted(packages_root.iterdir()):
        for sub, ext, regex in (("java", "java", NAMESPACE_RE_JAVA), ("python", "py", NAMESPACE_RE_PYTHON)):
            native_dir = pkg / "src" / "main" / sub / "hydra" / "sources"
            if not native_dir.is_dir():
                continue
            for f in sorted(native_dir.rglob(f"*.{ext}")):
                if any(part.startswith('.') for part in f.relative_to(native_dir).parts):
                    continue
                try:
                    m = regex.search(f.read_text(errors='replace'))
                except OSError:
                    continue
                if m:
                    out[m.group(1)] = str(f)
    return out


def discover_hydra_sources(packages_root: Path) -> dict:
    """Walk packages/*/src/main/hydra/**/*.hydra and return a namespace → file
    path map. Mirrors Hydra.Digest.discoverHydraSourceFiles."""
    out = {}
    if not packages_root.is_dir():
        return out
    for pkg in sorted(packages_root.iterdir()):
        src_dir = pkg / "src" / "main" / "hydra"
        if not src_dir.is_dir():
            continue
        for f in src_dir.rglob("*.hydra"):
            if any(part.startswith('.') for part in f.relative_to(src_dir).parts):
                continue
            try:
                m = HYDRA_MODULE_RE.search(f.read_text(errors='replace'))
            except OSError:
                continue
            if m:
                out[m.group(1)] = str(f)
    return out


def recorded_hashes(digest: dict) -> dict:
    """The digest's key → hash map. The current (v2) shape is a moduleHashes
    array of {key, value}; the old v1 shape was a 'hashes' object."""
    if 'moduleHashes' in digest:
        return {e['key']: e['value'] for e in digest['moduleHashes']}
    return digest.get('hashes', {})


def main() -> int:
    if len(sys.argv) != 3:
        print(f"Usage: {sys.argv[0]} <hydra-root> <digest-file>", file=sys.stderr)
        return 2
    hydra_root = Path(sys.argv[1]).resolve()
    digest_file = Path(sys.argv[2]).resolve()

    if not digest_file.is_file():
        print(f"  shell-fresh: digest absent ({digest_file}); cache miss", file=sys.stderr)
        return 1

    try:
        with open(digest_file) as f:
            digest = json.load(f)
    except (OSError, json.JSONDecodeError) as e:
        print(f"  shell-fresh: digest unreadable ({e}); cache miss", file=sys.stderr)
        return 1

    try:
        recorded = recorded_hashes(digest)
    except (KeyError, TypeError) as e:
        print(f"  shell-fresh: digest malformed ({e}); cache miss", file=sys.stderr)
        return 1
    if not recorded:
        print(f"  shell-fresh: digest empty; cache miss", file=sys.stderr)
        return 1

    packages_root = hydra_root / "packages"
    ns_files = discover_namespaces(packages_root)
    if not ns_files:
        print(f"  shell-fresh: no DSL sources found under {packages_root}; cache miss",
              file=sys.stderr)
        return 1
    hydra_files = discover_hydra_sources(packages_root)

    # Each recorded key names a DSL source (<namespace>) or a textual source
    # (hydraSource:<namespace>). Count parity: if a recorded source was removed
    # since the last digest, force a miss. We only enforce this for namespaces that
    # actually appear in the digest's universe (some DSL sources are exec-only or
    # test helpers — those won't have digest entries and are ignored here).
    def source_of(key):
        if key.startswith(HYDRA_SOURCE_PREFIX):
            return hydra_files.get(key[len(HYDRA_SOURCE_PREFIX):])
        return ns_files.get(key)

    missing = [k for k in recorded if source_of(k) is None]
    if missing:
        print(f"  shell-fresh: {len(missing)} recorded sources missing"
              f" (e.g. {missing[0]}); cache miss", file=sys.stderr)
        return 1
    # A textual source added for a module in the universe is an edit too.
    added = [ns for ns in hydra_files
             if ns in recorded and HYDRA_SOURCE_PREFIX + ns not in recorded]
    if added:
        print(f"  shell-fresh: {len(added)} new .hydra sources (e.g. {added[0]}); cache miss",
              file=sys.stderr)
        return 1

    # Hash each recorded source and compare.
    for key, recorded_hash in recorded.items():
        path = Path(source_of(key))
        try:
            current_hash = hash_file(path)
        except OSError as e:
            print(f"  shell-fresh: cannot hash {path}: {e}; cache miss", file=sys.stderr)
            return 1
        if current_hash != recorded_hash:
            print(f"  shell-fresh: hash mismatch for {key}; cache miss",
                  file=sys.stderr)
            return 1

    print(f"  shell-fresh: {len(recorded)} DSL sources clean; Phase 1 cache hit",
          file=sys.stderr)
    return 0


if __name__ == "__main__":
    sys.exit(main())
