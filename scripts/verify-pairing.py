#!/usr/bin/env python3
"""Verify that a bilingual pair has been edited together.

Each Markdown document `name.md` has a Chinese counterpart `name.zh.md` and a
record `name.i18n.yaml`. The record stores, per heading position, the hash of
the prose beneath it on each side. One side's hash changing while the record
still holds the old value means that side moved without review.

A hash record cannot tell whether the two sides say the same thing, and once
both sides have been re-recorded it no longer tells whether they ever did. So
the two sides are also compared with each other, structurally: a section with
more bullets, or a table with more rows, on one side than the other fails, and
`--write` refuses to record a pair that differs. A translation may reword a
sentence; it may not drop an item the other side has.

Sections are keyed by **position**, not by title. A translated heading does not
share a slug with its original, so a title-keyed record reports every section
as missing on both sides. Position is the one thing the two documents are
guaranteed to agree on; a heading inserted or removed on one side shifts every
following key and is reported, which is the intended behaviour — a structural
difference is exactly what this check exists to catch.

    verify-pairing.py                 check every pair in the repository
    verify-pairing.py --write         re-record hashes after review
    verify-pairing.py path/to/doc.md  check one pair

Exit status: 0 in sync, 1 out of sync, 2 malformed pair.
"""

from __future__ import annotations

import hashlib
import re
import sys
from pathlib import Path

HEADING = re.compile(r"^(#{1,6})\s+(.*?)\s*$")
FENCE = re.compile(r"^\s*(```|~~~)")


def shape(body: str) -> tuple[int, int]:
    """(bullets, table rows) in a section's prose.

    Counted outside fenced code, which is excluded for the same reason it is
    excluded from the hash: an example carries the same lines on both sides, so
    counting them would report a translation defect where there is only an
    untranslated example.
    """
    bullets = len(re.findall(r"^- ", body, re.M)) + len(re.findall(r"^\d+\. ", body, re.M))
    rows = len(re.findall(r"^\|", body, re.M))
    return bullets, rows


def sections(text: str) -> tuple[dict[str, str], dict[str, str], dict[str, tuple[int, int]]]:
    """Return (position key -> digest of prose, position key -> heading trail,
    position key -> the section's shape).

    Fenced code is excluded: a code block carries the same content on both
    sides, so hashing it would report a translation defect where there is only
    an untranslated example.
    """
    digests: dict[str, str] = {}
    trails: dict[str, str] = {}
    shapes: dict[str, tuple[int, int]] = {}
    stack: list[tuple[int, int]] = []  # (level, ordinal among siblings)
    titles: list[str] = []
    buf: list[str] = []
    in_fence = False
    current = ""

    def flush() -> None:
        if current:
            body = "\n".join(buf).strip()
            digests[current] = hashlib.sha256(body.encode()).hexdigest()[:16]
            shapes[current] = shape(body)

    for line in text.splitlines():
        if FENCE.match(line):
            in_fence = not in_fence
            continue
        if in_fence:
            continue
        m = HEADING.match(line)
        if m:
            flush()
            level = len(m.group(1))
            sibling = 1
            while stack and stack[-1][0] >= level:
                stack.pop()
                titles.pop()
            if stack:
                sibling = stack[-1][1] + 1
                stack[-1] = (stack[-1][0], sibling)
            stack.append((level, sibling))
            titles.append(m.group(2).strip())
            current = "/" + "/".join(str(o) for _, o in stack)
            trails[current] = " › ".join(titles)
            buf = []
        else:
            buf.append(line)
    flush()
    return digests, trails, shapes


def read_record(path: Path) -> dict[str, dict[str, str]]:
    rec: dict[str, dict[str, str]] = {}
    key = None
    for line in path.read_text(encoding="utf-8").splitlines():
        if not line.strip() or line.lstrip().startswith("#"):
            continue
        if not line.startswith((" ", "\t")):
            key = line.split("#", 1)[0].strip().rstrip(":")
            rec[key] = {}
            continue
        if key is None:
            raise ValueError(f"{path}: indented line before any section: {line!r}")
        k, _, v = line.strip().partition(":")
        rec[key][k.strip()] = v.strip()
    return rec


def order(key: str) -> list[int]:
    return [int(x) for x in key.strip("/").split("/")]


def write_record(path: Path, en: dict[str, str], zh: dict[str, str],
                 trails: dict[str, str], stem: str) -> None:
    lines = [
        f"# Bilingual-pair consistency record for {stem}.",
        "# Keyed by heading POSITION (1-based ordinals), because a translated",
        "# heading does not share a slug. The trailing comment names the English",
        "# section, for a reader. Re-record with:",
        "#   python3 scripts/verify-pairing.py --write",
    ]
    for key in sorted(set(en) | set(zh), key=order):
        lines.append(f"{key}:  # {trails.get(key, '')}")
        lines.append(f"  en: {en.get(key, '')}")
        lines.append(f"  zh: {zh.get(key, '')}")
    path.write_text("\n".join(lines) + "\n", encoding="utf-8")


def check(en_path: Path, write: bool) -> int:
    zh_path = en_path.with_suffix(".zh.md")
    rec_path = en_path.with_suffix(".i18n.yaml")
    if not zh_path.exists():
        print(f"FAIL {en_path}: missing {zh_path.name}")
        return 2
    if not write and not rec_path.exists():
        print(f"FAIL {en_path}: missing {rec_path.name}")
        return 2

    en, trails, en_shape = sections(en_path.read_text(encoding="utf-8"))
    zh, _, zh_shape = sections(zh_path.read_text(encoding="utf-8"))

    def differences() -> list[str]:
        """Sections whose two sides do not have the same shape.

        A record of hashes cannot see this once both sides have been re-recorded,
        which is why the two sides are compared with each other rather than with
        the record.
        """
        out: list[str] = []
        for key in sorted(set(en_shape) & set(zh_shape), key=order):
            if en_shape[key] == zh_shape[key]:
                continue
            label = trails.get(key, "")
            where = f"{key} ({label})" if label else key
            eb, er = en_shape[key]
            zb, zr = zh_shape[key]
            out.append(f"  {where}: en has {eb} items / {er} table rows,"
                       f" zh has {zb} items / {zr} table rows")
        return out

    if write:
        mismatch = differences()
        if mismatch:
            print(f"FAIL {en_path.name}: the two sides do not have the same shape")
            print("\n".join(mismatch))
            print("  fix both sides before re-recording")
            return 1
        write_record(rec_path, en, zh, trails, en_path.name)
        print(f"RECORDED {en_path.name}: {len(set(en) | set(zh))} sections")
        return 0

    rec = read_record(rec_path)
    problems: list[str] = differences()

    for key in sorted(set(en) | set(zh) | set(rec), key=order):
        want = rec.get(key)
        label = trails.get(key, "")
        where = f"{key} ({label})" if label else key
        if want is None:
            problems.append(f"  {where}: not recorded")
            continue
        for side, got in (("en", en), ("zh", zh)):
            have = got.get(key)
            if have is None:
                problems.append(f"  {where}: section missing on the {side} side")
            elif have != want.get(side, ""):
                problems.append(f"  {where}: the {side} side changed without the record")

    if problems:
        print(f"FAIL {en_path.name}:")
        print("\n".join(problems))
        print("  fix both sides, then re-record with --write")
        return 1

    print(f"OK   {en_path.name}: {len(rec)} sections in sync")
    return 0


def targets(argv: list[str]) -> list[Path]:
    if argv:
        return [Path(a) for a in argv]
    root = Path(__file__).resolve().parent.parent
    return sorted(
        p
        for p in root.rglob("*.md")
        if not p.name.endswith(".zh.md")
        and p.with_suffix(".zh.md").exists()
        and ".git" not in p.parts
    )


def main() -> int:
    write = "--write" in sys.argv[1:]
    args = [a for a in sys.argv[1:] if a != "--write"]
    files = targets(args)
    if not files:
        print("no bilingual pairs found")
        return 0
    rc = 0
    for f in files:
        rc = max(rc, check(f, write))
    return rc


if __name__ == "__main__":
    sys.exit(main())
