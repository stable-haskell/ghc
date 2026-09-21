#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Every Java test class under jvm/*/test is named by a gate reachable from check.

I3-5 repeated I2-1: `make jvm` compiles `jvm/*/test`, and a class with
`main` or `@Test` that no gate names stays green forever. A class counts
only when its simple name is a whole token in a recipe line of a target
reachable from `check`, or in a file that such a recipe discovers or names.
A comment, a target `check` does not reach, a longer identifier that
merely contains the name, and a mention that exists only in this file
do not count (I4-2, I5-1).
"""
from __future__ import annotations

import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MAKEFILE = ROOT / "Makefile"
_GUARD = Path(__file__).resolve()
DISCOVER = re.compile(r"unittest discover -s (\S+)")
MODULE = re.compile(r"unittest ((?:tests\.\S+\s*)+)")
ENTRY = re.compile(r"public static void main\s*\(|@Test\b")
_ASSIGN = re.compile(r"^\s*[A-Za-z0-9_.]+\s*(?:\?=|\+=|:=|=)")


def _strip_make_comment(line: str) -> str:
    out: list[str] = []
    quote: str | None = None
    i = 0
    while i < len(line):
        c = line[i]
        if quote is not None:
            out.append(c)
            if c == quote:
                quote = None
            i += 1
            continue
        if c in "\"'":
            quote = c
            out.append(c)
            i += 1
            continue
        if c == "#":
            break
        out.append(c)
        i += 1
    return "".join(out)


def check_reachable_recipes(makefile: str) -> list[str]:
    """Recipe lines of `check` and of every target it reaches, comments stripped."""
    rules: dict[str, tuple[list[str], list[str]]] = {}
    current: str | None = None
    for raw in makefile.splitlines():
        if raw.startswith("\t"):
            if current is not None:
                rules[current][1].append(_strip_make_comment(raw[1:]))
            continue
        if not raw.strip() or raw.lstrip().startswith("#"):
            current = None
            continue
        if _ASSIGN.match(raw):
            current = None
            continue
        head, sep, rest = raw.partition(":")
        if not sep or "=" in head:
            current = None
            continue
        names = head.split()
        if not names:
            current = None
            continue
        prereqs = rest.split("##", 1)[0].split()
        for n in names:
            prev_p, prev_r = rules.get(n, ([], []))
            rules[n] = (prev_p + prereqs, prev_r)
            current = n
    seen: set[str] = set()
    stack = ["check"]
    recipes: list[str] = []
    while stack:
        name = stack.pop()
        if name in seen or name not in rules:
            continue
        seen.add(name)
        prereqs, recs = rules[name]
        recipes.extend(recs)
        for p in prereqs:
            if p not in seen:
                stack.append(p)
    return recipes


def names_class(text: str, name: str) -> bool:
    return re.search(
        rf"(?<![A-Za-z0-9_]){re.escape(name)}(?![A-Za-z0-9_])",
        text,
    ) is not None


def gated_text(makefile: str, root: Path = ROOT) -> str:
    recipes = check_reachable_recipes(makefile)
    recipe_text = "\n".join(recipes)
    parts = [recipe_text]
    for rel in DISCOVER.findall(recipe_text):
        if rel == "." or rel.startswith("/") or ".." in Path(rel).parts:
            continue
        base = root / rel
        if not base.is_dir():
            continue
        for p in sorted(base.rglob("*")):
            if p.is_file() and p.suffix in {".py", ".java", ".hs"}:
                if p.resolve() == _GUARD:
                    continue
                parts.append(p.read_text(encoding="utf-8", errors="replace"))
    for blob in MODULE.findall(recipe_text):
        for mod in blob.split():
            rel = Path(*mod.split(".")).with_suffix(".py")
            path = root / rel
            if path.is_file() and path.resolve() != _GUARD:
                parts.append(path.read_text(encoding="utf-8", errors="replace"))
    return "\n".join(parts)


class JavaTestClassesAreGated(unittest.TestCase):
    def test_every_jvm_test_entry_is_named_by_a_makefile_target(self) -> None:
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("discover -s tests/goal0000", makefile)
        text = gated_text(makefile)
        missing = []
        roots = sorted(p for p in (ROOT / "jvm").glob("*/test") if p.is_dir())
        self.assertTrue(roots, "jvm/*/test disappeared; this check would pass having scanned nothing")
        seen = 0
        for root in roots:
            for java in sorted(root.rglob("*.java")):
                src = java.read_text(encoding="utf-8", errors="replace")
                if not ENTRY.search(src):
                    continue
                seen += 1
                name = java.stem
                if not names_class(text, name):
                    missing.append(str(java.relative_to(ROOT)))
        self.assertGreater(seen, 0, "no Java test entries found")
        self.assertEqual(missing, [], "compiled test classes no gate runs:\n" + "\n".join(missing))

    def test_comment_ungated_target_and_substring_do_not_count(self) -> None:
        """I4-2: the three holes the previous substring search accepted."""
        comment_and_other = (
            "check: gated\n"
            "gated:\n"
            "\t$(PYTHON) -m unittest discover -s tests/no-such-suite\n"
            "\t# PapUnsafeSharingEnvTest\n"
            "other: ## not a prerequisite of check\n"
            "\tjava -cp x ghcjvm.rts.PapUnsafeSharingEnvTest\n"
            "# StmCheck\n"
        )
        text = gated_text(comment_and_other, root=Path("/no-such-root-i4-2"))
        self.assertFalse(names_class(text, "PapUnsafeSharingEnvTest"))
        self.assertFalse(names_class(text, "StmCheck"))
        substring = (
            "check: gated\n"
            "gated:\n"
            "\tjava -cp x ghcjvm.rts.StmCheckExtra\n"
        )
        text2 = gated_text(substring, root=Path("/no-such-root-i4-2"))
        self.assertFalse(names_class(text2, "StmCheck"))
        self.assertTrue(names_class(text2, "StmCheckExtra"))

    def test_recipe_of_a_check_prerequisite_counts(self) -> None:
        makefile = (
            "check: goal0000-tests\n"
            "goal0000-tests:\n"
            "\tjava -cp .build ghcjvm.rts.PapUnsafeSharingEnvTest\n"
        )
        text = gated_text(makefile, root=Path("/no-such-root-i4-2"))
        self.assertTrue(names_class(text, "PapUnsafeSharingEnvTest"))

    def test_mention_only_in_the_guard_file_is_not_gated(self) -> None:
        """I5-1: this file lives under tests/foundation, which check discovers.

        OnlyInGuardCheck appears in no recipe and in no other scanned file.
        A guard that reads its own source would certify it.
        """
        text = gated_text(MAKEFILE.read_text(encoding="utf-8"))
        self.assertFalse(
            names_class(text, "OnlyInGuardCheck"),
            "the guard certified a class that appears only in its own source",
        )


if __name__ == "__main__":
    unittest.main()
