"""Carry `#` comments across a migration. The AST drops them, so they are re-attached textually.

A full-line `#` comment (not `##`, not the `# hydra-syntax:` header) is anchored to the next definition's
name and re-inserted before that definition's doc comment in the printed output; comments after the last
definition are appended. Trailing comments (`code # note`) are not carried: reported as a warning.
Usage: comments.py ORIGINAL.hydra MIGRATED.hydra  (rewrites MIGRATED in place)
"""
import re
import sys

STRING = re.compile(r'"(?:\\.|[^"\\])*"')
DEF = re.compile(r"^(?:term|type|primitive)\s+(`[^`]+`|\S+)")


def extract(text):
    anchored, pending, trailing = {}, [], []
    for n, line in enumerate(text.split("\n"), 1):
        s = line.strip()
        if s.startswith("#") and not s.startswith("##") and not s.startswith("# hydra-syntax:"):
            pending.append(s)
            continue
        m = DEF.match(line)
        if m:
            anchored.setdefault(m.group(1), []).extend(pending)
            pending = []
        elif " # " in STRING.sub("", line) and not s.startswith("##"):
            trailing.append(n)
    return anchored, pending, trailing


def reinsert(migrated, anchored, tail):
    lines, out, block_start = migrated.split("\n"), [], None
    for i, line in enumerate(lines):
        m = DEF.match(line)
        if m and anchored.get(m.group(1)):
            j = len(out)
            while j > 0 and out[j - 1].startswith("##"):
                j -= 1
            out[j:j] = anchored.pop(m.group(1))
        out.append(line)
    text = "\n".join(out)
    if tail:
        text = text.rstrip("\n") + "\n\n" + "\n".join(tail) + "\n"
    return text


if __name__ == "__main__":
    orig, mig = sys.argv[1], sys.argv[2]
    a, tail, trailing = extract(open(orig, encoding="utf-8").read())
    text = reinsert(open(mig, encoding="utf-8").read(), a, tail)
    open(mig, "w", encoding="utf-8").write(text)
    for n in trailing:
        print(f"warning: {orig}:{n}: trailing '#' comment not carried", file=sys.stderr)
