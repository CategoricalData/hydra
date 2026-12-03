#!/usr/bin/env python3
"""Safety guard around heads/haskell/bin/print-hydra-sources.sh (and so bin/reprint-hydra-sources.sh).

The print tool regenerates each .hydra file from its Haskell DSL twin. New kernel code is authored in .hydra only,
so a blind print would silently delete definitions the DSL does not have. This guard wraps the print:

  guard-hydra-print.py snapshot PACKAGES_DIR SNAPSHOT_DIR
      copy every .hydra file under PACKAGES_DIR/*/src/main/hydra to SNAPSHOT_DIR (before the print runs).
  guard-hydra-print.py check PACKAGES_DIR SNAPSHOT_DIR [--force]
      after the print, for every snapshotted file:
        - a module listed in some package.json "hydraAuthored" array is restored untouched (print skips it entirely);
        - otherwise, if the old file defined (term|type|primitive) names that the printed file lacks, the old file
          is restored and the module and the lost definitions are reported; the exit status is 1 unless --force,
          which keeps the printed file and only warns.
      Definitions that the printed file ADDS are fine (the DSL has more than the .hydra).

Definitions are the column-0 `term|type|primitive NAME` headers; the module is the `module NAME` line.
Exit status: 0 = clean, 1 = refused (lost definitions), 2 = usage error.
"""
import json
import re
import shutil
import sys
from pathlib import Path

DEF = re.compile(r"^(term|type|primitive)\s+(`[^`]+`|[^\s=:<(\[{]+)", re.M)
MOD = re.compile(r"^module\s+(\S+)", re.M)


def hydra_files(packages):
    for p in sorted(Path(packages).glob("*/src/main/hydra/**/*.hydra")):
        yield p


def authored(packages):
    names = set()
    for pj in Path(packages).glob("*/package.json"):
        names |= set(json.loads(pj.read_text()).get("hydraAuthored", []))
    return names


def defs(text):
    return {m.group(2) for m in DEF.finditer(text)}


def module_of(text):
    m = MOD.search(text)
    return m.group(1) if m else None


def snapshot(packages, snap):
    for p in hydra_files(packages):
        dest = Path(snap) / p.relative_to(packages)
        dest.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(p, dest)
    return 0


def check(packages, snap, force):
    skip, refused = authored(packages), []
    for old in sorted(Path(snap).rglob("*.hydra")):
        rel = old.relative_to(snap)
        cur = Path(packages) / rel
        old_text = old.read_text()
        new_text = cur.read_text() if cur.exists() else ""
        mod = module_of(old_text) or str(rel)
        if mod in skip:
            if new_text != old_text:
                shutil.copy2(old, cur)
                print(f"guard-hydra-print: {mod}: hydraAuthored, restored (print skips it)")
            continue
        lost = sorted(defs(old_text) - defs(new_text))
        if lost:
            refused.append((mod, lost))
            if force:
                print(f"guard-hydra-print: WARNING (--force): {mod} loses {len(lost)} definition(s): "
                      + ", ".join(lost), file=sys.stderr)
            else:
                shutil.copy2(old, cur)
    if refused and not force:
        for mod, lost in refused:
            print(f"guard-hydra-print: REFUSED {mod}: the .hydra defines {len(lost)} definition(s) its DSL twin "
                  f"lacks ({', '.join(lost)}); file restored. List the module in package.json \"hydraAuthored\" "
                  "if it is .hydra-authored, or pass --force to overwrite.", file=sys.stderr)
        return 1
    print("guard-hydra-print: OK")
    return 0


def main(argv):
    force = "--force" in argv
    args = [a for a in argv[1:] if a != "--force"]
    if len(args) == 3 and args[0] == "snapshot":
        return snapshot(args[1], args[2])
    if len(args) == 3 and args[0] == "check":
        return check(args[1], args[2], force)
    print(__doc__, file=sys.stderr)
    return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv))
