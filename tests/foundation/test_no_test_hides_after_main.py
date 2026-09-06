#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""No TestCase may be defined after its module's `if __name__` block.

Periodic review 928, M2. Two files had `unittest.main()` sitting above a
TestCase class, so a direct run collected fewer tests than the gate did:

    python3 test_refuse.py                 Ran 48
    python3 -m unittest test_refuse        Ran 52

Both suites use `unittest discover`, which collects by import and sees
everything, and `test_documented_suite_counts` counts by AST and also sees
everything. So the gate is honest and the person editing the file is the one
who gets the false green -- exactly the reader least able to notice.

Both instances arrived the same way: a class appended to the end of a file
that already ended with its `__main__` block. That is a mechanical
consequence of appending, not a lapse of attention, so it will happen again.
This closes the class rather than the two instances.

`test_refuse.py` already carried a test whose stated reason is that "anyone
running this suite alone while editing this file gets a green board" -- and
it was one of the two files affected.
"""
from __future__ import annotations

import ast
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def _tracked_test_modules() -> list[Path]:
    out = subprocess.run(
        ["git", "ls-files", "-z", "--", "*test_*.py"], cwd=str(ROOT),
        capture_output=True, text=True, check=True).stdout
    return [ROOT / q for q in out.split("\0") if q and "/oracle/" not in f"/{q}"]


class NoTestHidesAfterMain(unittest.TestCase):
    def test_no_TestCase_is_defined_below_the_main_block(self) -> None:
        mods = _tracked_test_modules()
        self.assertGreater(
            len(mods), 20,
            "the enumeration found almost no test modules; a sweep over an "
            "empty set passes while checking nothing")

        offenders: list[str] = []
        for q in mods:
            try:
                tree = ast.parse(q.read_text(encoding="utf-8"))
            except SyntaxError:
                continue
            main_line = None
            for n in tree.body:
                if (isinstance(n, ast.If)
                        and isinstance(n.test, ast.Compare)
                        and isinstance(n.test.left, ast.Name)
                        and n.test.left.id == "__name__"):
                    main_line = n.lineno
            if main_line is None:
                continue
            for n in tree.body:
                if isinstance(n, ast.ClassDef) and n.lineno > main_line:
                    offenders.append(
                        f"{q.relative_to(ROOT)}:{n.lineno}: class {n.name} is "
                        f"defined below `if __name__` at line {main_line}")

        self.assertEqual(
            offenders, [],
            "a TestCase sits below its module's __main__ block, so running "
            "that file directly collects fewer tests than the gate does:\n  "
            + "\n  ".join(offenders))


if __name__ == "__main__":
    unittest.main()
