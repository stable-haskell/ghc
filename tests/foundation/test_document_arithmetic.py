#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Arithmetic written in a tracked document must actually add up.

This class has produced two false claims in this repository, both in evidence
files whose whole purpose is to be checkable:

  * "21x, 3x, 2x, and six singletons" explaining a population of 33.
    21 + 3 + 2 + 6 = 32. It was seven singletons. The error sat INSIDE a
    correction that fixed a different arithmetic error.
  * "four suites, 261 tests" printed two lines above a breakdown summing to
    267, after a repair updated the total and left the parts.

Both were caught by a reader doing the sum by hand. A sum written down is a
checkable claim, so it is checked here rather than trusted -- the cheapest
possible guard against the one mistake this project keeps making in prose.

Scope: expressions of the form `a + b + c = n` appearing in tracked Markdown.
Not every number in a document, which no test can verify; only the ones the
author asserted a relationship between.
"""
from __future__ import annotations

import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

#: `1 + 2 + 3 = 6`, tolerating backticks and surrounding prose. At least two
#: addends, so a bare `x = y` is not swept in.
# The lookahead must reject a DECIMAL continuation (`33.5`) without
# rejecting a sentence-ending period (`= 33.`). A first version used
# `(?![\d.])`, which excluded both -- so it matched nothing that ended a
# sentence and silently caught neither historical error above. A guard
# against checks that cannot fail, that could not fail.
SUM = re.compile(r"(?<![\d.])(\d{1,6}(?:\s*\+\s*\d{1,6}){1,9})\s*=\s*(\d{1,7})(?!\.?\d)")


class DocumentArithmeticTests(unittest.TestCase):
    def _tracked_markdown(self) -> list[Path]:
        out = subprocess.run(["git", "-C", str(ROOT), "ls-files", "*.md"],
                             capture_output=True, text=True, check=True).stdout
        return [ROOT / p for p in out.split("\n") if p]

    def test_every_stated_sum_in_a_tracked_document_is_correct(self) -> None:
        docs = self._tracked_markdown()
        # Control: a scan over no documents, or one whose regex matches
        # nothing anywhere, would pass having checked nothing.
        self.assertGreater(len(docs), 20, "too few tracked .md files; scan is broken")

        checked = 0
        wrong: list[str] = []
        for d in docs:
            text = d.read_text(encoding="utf-8", errors="replace")
            for lineno, line in enumerate(text.splitlines(), 1):
                for m in SUM.finditer(line):
                    addends = [int(x) for x in re.findall(r"\d+", m.group(1))]
                    total = int(m.group(2))
                    checked += 1
                    if sum(addends) != total:
                        wrong.append(
                            f"{d.relative_to(ROOT)}:{lineno}: "
                            f"{' + '.join(map(str, addends))} = {total}, "
                            f"but the sum is {sum(addends)}")

        self.assertGreater(
            checked, 0,
            "no stated sums found in any tracked document; either the "
            "convention of writing sums down was abandoned, or this regex "
            "stopped matching -- both mean this test now checks nothing")
        self.assertEqual(wrong, [], "arithmetic in tracked documents:\n" + "\n".join(wrong))


if __name__ == "__main__":
    unittest.main()
