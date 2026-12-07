#!/usr/bin/env python3
"""Check that every component this repository ships has a contract document.

    python3 scripts/verify-contracts.py

Exit status: 0 every component is documented, 1 otherwise.
"""

from __future__ import annotations

import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
DOCS = ROOT / "docs" / "reference"

COMPONENTS = {
    "eutopia-protocol-host": "protocol-host",
    "eutopia-protocol-acp": "acp",
    "eutopia-protocol-a2a": "a2a",
    "eutopia-acp-app": "acp-app",
}

PROVIDERS = ("spawn", "fork", "acp")
DOCUMENTS = sorted(COMPONENTS.values())

failures: list[str] = []
passes = 0


def check(name: str, ok: bool, detail: str = "") -> None:
    global passes
    if ok:
        passes += 1
        print(f"ok   {name}")
    else:
        failures.append(name)
        print(f"FAIL {name}" + (f"\n     {detail}" if detail else ""))


def read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def test_every_component_has_a_document() -> None:
    missing = []
    for component, doc in COMPONENTS.items():
        path = DOCS / f"{doc}.md"
        if not path.exists():
            missing.append(f"{component}: no {doc}.md")
        elif component not in read(path) and component not in read(ROOT / "README.md"):
            missing.append(f"{component}: named in neither {doc}.md nor README")
    check("every component is named in a document", not missing, "; ".join(missing))


def test_every_document_has_a_scope() -> None:
    missing = [d for d in DOCUMENTS
               if not re.search(r"^#{2,4} (Scope|范围)$", read(DOCS / f"{d}.md"), re.M)]
    check("every document states its scope", not missing, ", ".join(missing))


def test_scope_states_what_it_excludes() -> None:
    vague = []
    for d in DOCUMENTS:
        text = read(DOCS / f"{d}.md")
        m = re.search(r"^#{2,4} (Scope|范围)\n\n(.*?)(?=\n#{1,4} )", text, re.S | re.M)
        if not m:
            continue
        body = re.sub(r"\s+", " ", m.group(2))
        if not re.search(r"(\bdoes not\b|\bdo not\b|不)", body, re.I):
            vague.append(d)
    check("every scope states what the document does not cover", not vague, ", ".join(vague))


def test_readme_lists_every_component() -> None:
    readme = read(ROOT / "README.md")
    missing = [c for c in COMPONENTS if c not in readme]
    check("the README names every component", not missing, ", ".join(missing))


def test_no_private_topology() -> None:
    pattern = re.compile(r"(astra-lab\.org|nb\.internal|10\.\d+\.\d+\.\d+|192\.168\.|\.kdbx|KeePass)")
    offenders = []
    for path in list(DOCS.glob("*.md")) + [ROOT / "README.md", ROOT / "AGENTS.md"]:
        for i, line in enumerate(read(path).splitlines(), 1):
            if pattern.search(line):
                offenders.append(f"{path.name}:{i}")
    check("committed content names no internal host or credential path",
          not offenders, ", ".join(offenders))




def test_control_and_data_are_separate() -> None:
    """The host carries the control plane; the data plane reaches the caller elsewhere."""
    text = read(DOCS / "protocol-host.md").lower()
    check("control and data are stated as separate paths",
          "two planes" in text or "两个平面" in text)


def test_adapter_translates_not_implements() -> None:
    """An adapter translates a protocol; it does not implement the operations."""
    for doc in ("acp", "a2a"):
        text = read(DOCS / f"{doc}.md").lower()
        check(f"{doc}: the adapter is stated to translate, not implement",
              "translat" in text or "翻译" in text)


def test_a_task_is_a_session() -> None:
    """A2A tasks and host sessions share one mapping."""
    text = read(DOCS / "a2a.md").lower()
    check("a task is stated to be a session",
          "a task is a session" in text or "一个任务就是一个会话" in text)


def test_bundle_is_not_a_role() -> None:
    """Which role a deployment holds is not a property of the bundle it ships."""
    text = read(DOCS / "acp-app.md").lower()
    check("a bundle is stated not to be a role",
          "not a role" in text or "不是一个角色" in text)

def main() -> int:
    tests = [v for k, v in sorted(globals().items()) if k.startswith("test_")]
    for t in tests:
        t()
    print(f"\npassed: {passes}  failed: {len(failures)}")
    if failures:
        print("\nfailures:")
        for f in failures:
            print(f"  {f}")
    return 0 if not failures else 1


if __name__ == "__main__":
    sys.exit(main())
