#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Periodic review 871, M7.

`scripts/validate_handoff.py` carries the comment

    # VALIDATE_HANDOFF_ROOT is a measurement aid only (unset in every gate).

which is an assertion with nothing enforcing it. Pointed at another VALID copy
of this repository -- a `.worktrees/` checkout, a `git archive` extraction, a
scratch mirror -- `make validate` prints "handoff validation passed" about that
copy while the real tree goes unvalidated. Several such copies exist one `cd`
away in this working tree.

The variable earns its keep: `test_validate_handoff_walk` needs it to point the
walk at a synthetic tree. So this does not remove it; it turns the comment into
a check, which is the difference between a claim and a guarantee.
"""
from __future__ import annotations

import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
VAR = "VALIDATE_HANDOFF_ROOT"


class ValidateHandoffRootTests(unittest.TestCase):
    def _tracked(self, *patterns: str) -> list[Path]:
        out = subprocess.run(["git", "-C", str(ROOT), "ls-files", *patterns],
                             capture_output=True, text=True, check=True).stdout
        return [ROOT / p for p in out.split("\n") if p]

    def test_no_makefile_recipe_sets_the_override(self) -> None:
        makefiles = self._tracked("Makefile", "**/Makefile", "*.mk", "**/*.mk")
        # Control: a scan over nothing would pass having measured nothing.
        self.assertTrue(makefiles, "no Makefile found; the scan measured nothing")
        offenders = []
        for f in makefiles:
            for n, line in enumerate(f.read_text(encoding="utf-8",
                                                 errors="replace").splitlines(), 1):
                if re.search(rf"\b{VAR}\s*[:?+]?=", line) or \
                   re.search(rf"\b{VAR}=\S", line):
                    offenders.append(f"{f.relative_to(ROOT)}:{n}: {line.strip()}")
        self.assertEqual(offenders, [],
                         f"{VAR} redirects the walk; a gate that sets it would "
                         f"validate some other tree and report a pass about it")

    def test_the_comment_that_makes_the_claim_still_exists(self) -> None:
        """If the claim is reworded away, this test's subject is gone with it."""
        src = (ROOT / "scripts/validate_handoff.py").read_text(encoding="utf-8")
        self.assertIn(VAR, src, "the override is gone; retire this guard too")
        self.assertIn("unset in every gate", src,
                      "the claim this test enforces was reworded; re-point the test")


if __name__ == "__main__":
    unittest.main()
