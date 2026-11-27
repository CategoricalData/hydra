#!/usr/bin/env python3
"""Per-package seed check for dist/haskell (#825, #846).

dist/haskell/ is gitignored, and the Haskell head compiles every package's
dist/haskell/<pkg>/src/main/haskell as a source-dir before anything regenerates it.
A package tree that is absent, incomplete, or stale against its tracked dist/json
therefore wedges the head build ("Could not find module", "Not in scope"), and the
host that would regenerate it is the one that cannot build (#459 circular seed).
bin/sync.sh asks this script which packages need reseeding through the Java-host
seeder (heads/java/bin/seed-dist-haskell.sh) before the head is built.

A package needs reseeding if any of these hold:
  - dist/haskell/<pkg> is absent;
  - a module listed in its manifest.json (mainModules, testModules) has no generated
    .hs file, e.g. a deleted dist/haskell/hydra-java/.../Coder.hs (#846);
  - its stamp, dist/haskell/<pkg>/build/seed-input.sha256, is absent or differs from
    the content hash of dist/json/<pkg>/src (#825: a rebase past a JSON change).

Derived modules (DSL wrappers, encoders, decoders) are covered by the content hash,
not by the file check: the seeder emits DSL wrappers only for some packages.

The content hash is byte-compatible with the original sync.sh kernel stamp:
  cd dist/json/<pkg> && find src -name '*.json' | sort | xargs sha256sum | sha256sum

Usage:
  check-haskell-seed.py stale <hydra-root> <pkg>...   print "<pkg><TAB><reason>" per stale package
  check-haskell-seed.py record <hydra-root> <pkg>...  write the stamp of each package
Packages without a dist/json/<pkg>/src/main/json/manifest.json are skipped.
Exit 0 on success, 2 on usage error.
"""
import hashlib
import json
import sys
from pathlib import Path

STAMP_REL = "build/seed-input.sha256"


def json_hash(json_pkg: Path) -> str:
    lines = []
    for path in sorted((p.relative_to(json_pkg).as_posix() for p in (json_pkg / "src").rglob("*.json")),
                       key=lambda s: s.encode()):
        lines.append(hashlib.sha256((json_pkg / path).read_bytes()).hexdigest() + "  " + path + "\n")
    return hashlib.sha256("".join(lines).encode()).hexdigest()


def module_path(module: str) -> str:
    return "/".join(s[:1].upper() + s[1:] for s in module.split(".")) + ".hs"


def stale_reason(root: Path, pkg: str):
    json_pkg = root / "dist/json" / pkg
    hs_pkg = root / "dist/haskell" / pkg
    if not hs_pkg.is_dir():
        return "missing dist/haskell/" + pkg
    manifest = json.loads((json_pkg / "src/main/json/manifest.json").read_text())
    missing = [hs_pkg / "src" / sset / "haskell" / module_path(m)
               for key, sset in (("mainModules", "main"), ("testModules", "test"))
               for m in manifest.get(key, [])
               if not (hs_pkg / "src" / sset / "haskell" / module_path(m)).is_file()]
    if missing:
        more = " (and %d more)" % (len(missing) - 1) if len(missing) > 1 else ""
        return "missing " + missing[0].relative_to(root).as_posix() + more
    stamp = hs_pkg / STAMP_REL
    if not stamp.is_file():
        return "no seed stamp for dist/haskell/" + pkg
    if stamp.read_text().strip() != json_hash(json_pkg):
        return "dist/haskell/%s differs from dist/json/%s" % (pkg, pkg)
    return None


def main(argv) -> int:
    if len(argv) < 3 or argv[0] not in ("stale", "record"):
        print(__doc__, file=sys.stderr)
        return 2
    command, root, pkgs = argv[0], Path(argv[1]), argv[2:]
    pkgs = [p for p in pkgs if (root / "dist/json" / p / "src/main/json/manifest.json").is_file()]
    for pkg in pkgs:
        if command == "stale":
            reason = stale_reason(root, pkg)
            if reason:
                print(pkg + "\t" + reason)
        else:
            stamp = root / "dist/haskell" / pkg / STAMP_REL
            stamp.parent.mkdir(parents=True, exist_ok=True)
            stamp.write_text(json_hash(root / "dist/json" / pkg) + "\n")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
