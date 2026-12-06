# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Pixel ``w179``
bare ``$s<base>`` specialization ``GhostRow`` edge.

Defect: the job-1460 pixel report refuses rows such as ``$w$spmapu$hofspec0``
with ``automatic worker selection refused: BadRecord (GhostRow ...)``. GHC's
specialiser names clones ``$s<base>`` (no caller ``_$s`` infix), which no
``NativePlanAuto`` layer stripped.

Fix: ``NativePlanAuto.specPrefixBase`` strips the position-zero ``$s`` layer
(Note [Derived GHC worker provenance]); the base must still be a bound
top-level worker and the lane inert.

Scope: decider contract via the real check binaries plus a Python mirror of
the prefix grammar. End-to-end pixel acceptance stays with the campaign.
"""

from __future__ import annotations

import os
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PLAN_AUTO_HS = ROOT / "native-hs" / "plan" / "NativePlanAuto.hs"
PLAN_AUTO_CHECK_HS = ROOT / "native-hs" / "plan" / "NativePlanAutoCheck.hs"
BINS = [ROOT / ".build" / "native-cli" / "bin" / n
        for n in ("plan-auto-check", "plan-auto-ast-check")]


def strip_layer(name: str):
    """Mirror of the '$w' and '$s' position-zero prefix layers."""
    for prefix in ("$w", "$s"):
        if name.startswith(prefix) and len(name) > len(prefix):
            return name[len(prefix):]
    return None


def derived(name: str, bound: set[str]) -> bool:
    for _ in range(8):
        base = strip_layer(name)
        if base is None:
            return False
        if base in bound:
            return True
        name = base
    return False


BOUND = {"go", "pmapu"}


class PositiveTests(unittest.TestCase):
    def test_check_binaries_pass(self) -> None:
        for b in BINS:
            if not (b.is_file() and os.access(b, os.X_OK)):
                self.skipTest(f"check binary not built here ({b.name})")
            r = subprocess.run([str(b)], stdout=subprocess.PIPE,
                               stderr=subprocess.STDOUT, text=True, cwd=str(ROOT),
                               stdin=subprocess.DEVNULL, timeout=600)
            self.assertEqual(r.returncode, 0, r.stdout)
            self.assertIn("checks passed", r.stdout)

    def test_live_shapes_admitted(self) -> None:
        for n in ("$sgo", "$w$sgo", "$w$spmapu", "$spmapu"):
            self.assertTrue(derived(n, BOUND), n)


class NegativeTests(unittest.TestCase):
    def test_forged_shapes_refused(self) -> None:
        for n in ("$s", "$sevil", "evil$sgo", "$w$sevil", "$"):
            self.assertFalse(derived(n, BOUND), n)

    def test_haskell_refusal_legs_present(self) -> None:
        text = PLAN_AUTO_CHECK_HS.read_text(encoding="utf-8")
        for leg in ("forged specialization base still ghost-refuses",
                    "bare specialization prefix still ghost-refuses",
                    "selectable bare specialization still ghost-refuses"):
            self.assertIn(leg, text)


class RegressionTests(unittest.TestCase):
    def test_prefix_layer_pinned(self) -> None:
        src = PLAN_AUTO_HS.read_text(encoding="utf-8")
        self.assertIn("specPrefixBase", src)
        self.assertIn("Note [Derived GHC worker provenance]", src)
        text = PLAN_AUTO_CHECK_HS.read_text(encoding="utf-8")
        for leg in ("bare specialization prefix scopes out",
                    "worker over bare specialization scopes out",
                    "hofspec over bare specialization scopes out"):
            self.assertIn(leg, text)


if __name__ == "__main__":
    unittest.main()
