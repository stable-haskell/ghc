#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""A documented per-suite test count must match the tree.

This has now drifted five times in one session, always the same way: a
document states "adapter N, identity M, sentinel P, jstg Q", a later commit
adds a test, and the document keeps the old number while remaining internally
consistent. `test_document_arithmetic` catches a total that disagrees with its
own parts; it cannot catch parts that agree with each other and disagree with
the repository.

Counting is STATIC -- test methods found by AST, no imports and no execution --
because a guard that ran the suites would be slow, circular, and would not work
from inside one of them. Verified equal to the runtime counts at the commit
that introduced this: 66 / 29 / 18 / 167.

Scope is the documents that describe CURRENT state. An evidence file quoting
an old count at a named commit is a historical record and is left alone; those
are the ones that say "at `<sha>`" and mean it.
"""
from __future__ import annotations

import ast
import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SUITES = ("adapter", "identity", "sentinel", "jstg")

#: "adapter 66, identity 29, sentinel 18, jstg 167" and the parenthesised
#: form "adapter (66), identity (29), ...".
CLAIM = re.compile(
    r"adapter\s*\(?(\d+)\)?,\s*identity\s*\(?(\d+)\)?,\s*"
    r"sentinel\s*\(?(\d+)\)?,\s*jstg\s*\(?(\d+)\)?", re.I)

#: "(66+29+18+167 = 280)" style breakdowns.
SUMFORM = re.compile(r"\((\d+)\+(\d+)\+(\d+)\+(\d+)\s*=\s*(\d+)\)")


def _static_counts() -> dict[str, int]:
    out: dict[str, int] = {}
    for pkg in SUITES:
        n = 0
        for f in sorted((ROOT / "patches/ghc" / pkg).glob("test_*.py")):
            tree = ast.parse(f.read_text(encoding="utf-8"))
            for cls in (c for c in ast.walk(tree) if isinstance(c, ast.ClassDef)):
                for m in cls.body:
                    if (isinstance(m, (ast.FunctionDef, ast.AsyncFunctionDef))
                            and m.name.startswith("test")):
                        n += 1
        out[pkg] = n
    return out


class DocumentedSuiteCountTests(unittest.TestCase):
    def _current_state_documents(self) -> list[Path]:
        out = subprocess.run(["git", "-C", str(ROOT), "ls-files", "*.md"],
                             capture_output=True, text=True, check=True).stdout
        keep = []
        for rel in out.split("\n"):
            if not rel:
                continue
            if rel.endswith("AC-STATUS.md") or "completion" in rel.lower():
                keep.append(ROOT / rel)
        return keep

    def test_the_MAKEFILE_help_count_matches_the_tree(self) -> None:
        """Periodic review 928, M1/L1 -- the count a developer actually reads.

        `make help` prints `adapter-tests: ... (N tests)`, and N had said 190
        since the commit that wrote it, against a tree of 308. It was already
        stale when written: that commit's own subject says "192".

        This guard could not see it. Its scope is `.md` files named
        `AC-STATUS.md` or containing "completion", so the Makefile -- the one
        place a developer reads a count without opening an evidence
        directory -- was outside it. Neither could `test_document_arithmetic`,
        which matches `a + b = n` in digits only.

        The alternative was deleting the number. That loses the information
        for the reader most likely to want it, so the number stays and the
        guard grows to cover it instead.
        """
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        m = re.search(r"^adapter-tests:.*?\((\d+) tests\)", text, re.M)
        self.assertIsNotNone(
            m, "the adapter-tests help line no longer carries a `(N tests)` "
               "count; if that was deliberate, delete this test in the same "
               "commit rather than leaving it unable to fail")
        documented = int(m.group(1))
        tree = sum(_static_counts().values())
        self.assertEqual(
            documented, tree,
            f"`make help` advertises {documented} adapter tests; the tree has "
            f"{tree}. This is the count a developer reads first.")

    def test_every_documented_suite_breakdown_matches_the_tree(self) -> None:
        counts = _static_counts()
        # Control: the counter itself must find tests. Zero would make every
        # comparison below vacuous.
        for pkg, n in counts.items():
            self.assertGreater(n, 5, f"{pkg}: static count {n} is implausible")

        docs = self._current_state_documents()
        self.assertTrue(docs, "no current-state documents found; scan is broken")

        checked = 0
        wrong: list[str] = []
        for d in docs:
            for lineno, line in enumerate(
                    d.read_text(encoding="utf-8", errors="replace").splitlines(), 1):
                m = CLAIM.search(line)
                if m:
                    checked += 1
                    got = dict(zip(SUITES, (int(x) for x in m.groups())))
                    if got != counts:
                        wrong.append(f"{d.relative_to(ROOT)}:{lineno}: "
                                     f"documents {got}, tree has {counts}")
                s = SUMFORM.search(line)
                if s:
                    checked += 1
                    parts = [int(x) for x in s.groups()[:4]]
                    if parts != [counts[p] for p in SUITES]:
                        wrong.append(f"{d.relative_to(ROOT)}:{lineno}: "
                                     f"breakdown {parts}, tree has "
                                     f"{[counts[p] for p in SUITES]}")

        self.assertGreater(
            checked, 0,
            "no suite breakdown found in any current-state document; either "
            "the convention was abandoned or this pattern stopped matching, "
            "and both mean this test now checks nothing")
        self.assertEqual(wrong, [],
                         "documented suite counts have drifted from the tree:\n"
                         + "\n".join(wrong))


if __name__ == "__main__":
    unittest.main()
