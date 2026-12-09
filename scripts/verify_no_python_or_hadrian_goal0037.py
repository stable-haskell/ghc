#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 Phase C4 mechanical gate: zero Python, zero Hadrian.

Scans every Goal 0037 build target -- ``mk/goal0037-stage12.mk``,
``cabal.project.stage1``, ``cabal.project.stage2`` and all files under
``native-hs/unified-ghc*`` -- and fails closed on any Hadrian invocation
or import (``INV-COMP-007``) or any Python interpreter reference
(``INV-COMP-006`` + Practical Acceptance).

Mechanical token rules (case-insensitive):

* ``hadrian`` is refused everywhere EXCEPT:
  (a) the documented ``Hadrian-free`` marker token (cf. the w254
      ``Hadrian-free`` negative gate);
  (b) Haskell ``*UsesHadrian`` negative-contract descriptor identifiers
      (``backendUsesHadrian = False``, ...) in ``.hs`` files only;
  (c) a ``hadrian=`` diagnostic key label (``" hadrian=" ++ show ...``)
      in ``.hs`` files only.
  Anything else -- ``import Hadrian.*``, a ``hadrian`` make target or
  recipe, ``build-tool-depends`` on hadrian, bare ``hadrian`` prose --
  is a violation.
* ``python``/``python3`` is refused everywhere EXCEPT the negative
  prose ``no Python`` / ``zero Python`` / ``without Python`` (whitespace
  may span a line break, as in the wrapped ``.cabal`` descriptions).
  Shebangs, ``readProcess``/``rawSystem`` literals, and make recipes
  invoking ``python`` therefore fail.
* ``*.py`` file references are refused EXCEPT foundation test modules
  (``test_*.py``), which the stage comments cite as oracle provenance.

A missing required target (or an undecodable file) also fails closed:
absence of evidence is not evidence of absence. Diagnostics go to
stderr with zero stdout bytes on failure; success prints one ``ok``
line to stdout and exits 0.
"""
from __future__ import annotations

import argparse
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

REQUIRED_TOP = (
    Path("mk/goal0037-stage12.mk"),
    Path("cabal.project.stage1"),
    Path("cabal.project.stage2"),
)
NATIVE_HS = Path("native-hs")
NATIVE_PREFIX = "unified-ghc"

HADRIAN_TOKEN = re.compile(r"[A-Za-z0-9_'\-]*hadrian[A-Za-z0-9_'\-]*", re.IGNORECASE)
USES_HADRIAN = re.compile(r"[a-z0-9_']*useshadrian", re.IGNORECASE)
PYTHON_TOKEN = re.compile(r"[A-Za-z0-9_']*python3?[A-Za-z0-9_']*", re.IGNORECASE)
NEGATIVE_PROSE = re.compile(r"(no|zero|without)\s+$", re.IGNORECASE)
DOT_PY = re.compile(r"[A-Za-z0-9_\-]+\.py\b")
TEST_PY = re.compile(r"test_.*\.py", re.IGNORECASE)


def target_files(root: Path) -> tuple[list[Path], list[str]]:
    """Return (existing target files, missing-target errors)."""
    found: list[Path] = []
    problems: list[str] = []
    for rel in REQUIRED_TOP:
        candidate = root / rel
        if candidate.is_file():
            found.append(candidate)
        else:
            problems.append(f"missing required Goal 0037 target: {rel}")
    native = root / NATIVE_HS
    if not native.is_dir():
        problems.append(f"missing required Goal 0037 source tree: {NATIVE_HS}/")
        return found, problems
    hits: list[Path] = []
    for top in sorted(native.iterdir()):
        if top.name.startswith(NATIVE_PREFIX) and (top.is_file() or top.is_dir()):
            if top.is_file():
                hits.append(top)
            else:
                hits.extend(p for p in sorted(top.rglob("*")) if p.is_file())
    if not hits:
        problems.append(f"no {NATIVE_HS}/{NATIVE_PREFIX}* sources under {root}")
    found.extend(hits)
    return found, problems


def line_of(text: str, offset: int) -> int:
    return text.count("\n", 0, offset) + 1


def hadrian_violations(path: Path, text: str) -> list[str]:
    out: list[str] = []
    is_hs = path.suffix == ".hs"
    for match in HADRIAN_TOKEN.finditer(text):
        token = match.group(0)
        lowered = token.lower()
        if lowered == "hadrian-free":
            continue
        if is_hs and USES_HADRIAN.fullmatch(lowered):
            continue
        if is_hs and text[match.end():match.end() + 1] == "=":
            continue
        out.append(f"{path}:{line_of(text, match.start())}: hadrian reference: {token!r}")
    return out


def python_violations(path: Path, text: str) -> list[str]:
    out: list[str] = []
    for match in PYTHON_TOKEN.finditer(text):
        prefix = text[max(0, match.start() - 16):match.start()]
        if NEGATIVE_PROSE.search(prefix):
            continue
        out.append(
            f"{path}:{line_of(text, match.start())}: python reference: {match.group(0)!r}"
        )
    for match in DOT_PY.finditer(text):
        if TEST_PY.fullmatch(match.group(0)):
            continue
        out.append(f"{path}:{line_of(text, match.start())}: python script reference: {match.group(0)!r}")
    return out


def scan(root: Path) -> list[str]:
    files, problems = target_files(root)
    violations = list(problems)
    for path in sorted(files):
        try:
            text = path.read_text(encoding="utf-8")
        except (OSError, UnicodeDecodeError) as exc:
            violations.append(f"{path}: unreadable target file: {exc}")
            continue
        rel = path.relative_to(root) if path.is_absolute() else path
        violations.extend(hadrian_violations(rel, text))
        violations.extend(python_violations(rel, text))
    return violations


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Fail closed on Python/Hadrian references in Goal 0037 targets."
    )
    parser.add_argument("--root", type=Path, default=ROOT, help="repository root to scan")
    args = parser.parse_args(argv)
    root = args.root
    if not root.is_dir():
        print(f"goal0037-c4: not a directory: {root}", file=sys.stderr)
        return 1
    violations = scan(root)
    if violations:
        for violation in violations:
            print(f"goal0037-c4: {violation}", file=sys.stderr)
        return 1
    count = len(target_files(root)[0])
    print(f"goal0037-c4: ok ({count} files, zero python, zero hadrian)")
    return 0


if __name__ == "__main__":
    sys.exit(main())
