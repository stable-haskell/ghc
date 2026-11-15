# SPDX-License-Identifier: Apache-2.0
"""Frontend co-tune level gate: dashed and dashless opt spellings agree.

Wave 25 enables ``-funbox-small-strict-fields`` co-tuning by default at
``-O1``/``-O2`` (never at ``-O0``). ``scripts/run_nofib.py`` spells levels
with a leading dash (``frontend_opt_for`` returns ``-O1``) while
``benchmarks/harness/compile_adapters.py`` spells them dashless
(``build_command`` emits ``f"-{opt}"``); both helpers must resolve the
same gate either way, with explicit CLI choice first and
``GHC_JVM_FRONTEND_COTUNE=0/1`` second.
"""
from __future__ import annotations

import os
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
HARNESS = ROOT / "benchmarks" / "harness"
for _entry in (str(SCRIPTS), str(HARNESS)):
    if _entry not in sys.path:
        sys.path.insert(0, _entry)

from compile_adapters import (  # noqa: E402
    FRONTEND_COTUNE_ENV,
    FRONTEND_COTUNE_FLAGS as ADAPTER_FLAGS,
)
from compile_adapters import frontend_cotune_enabled as adapter_gate
from run_nofib import FRONTEND_COTUNE_FLAGS as NOFIB_FLAGS  # noqa: E402
from run_nofib import frontend_cotune_enabled as nofib_gate

GATES = (nofib_gate, adapter_gate)


class FrontendCotuneGateTests(unittest.TestCase):
    def tearDown(self) -> None:
        os.environ.pop(FRONTEND_COTUNE_ENV, None)

    def test_flag_set_carries_funbox_small_strict_fields(self) -> None:
        pinned = (
            "-fdicts-strict",
            "-fspec-constr",
            "-flate-dmd-anal",
            "-funbox-small-strict-fields",
        )
        self.assertEqual(tuple(ADAPTER_FLAGS), pinned)
        self.assertEqual(tuple(NOFIB_FLAGS), pinned)

    def test_default_on_at_o1_o2_either_spelling(self) -> None:
        os.environ.pop(FRONTEND_COTUNE_ENV, None)
        for gate in GATES:
            for opt in ("O1", "O2", "-O1", "-O2"):
                self.assertTrue(gate(None, opt), f"{gate.__module__} {opt}")

    def test_default_off_at_o0_either_spelling(self) -> None:
        os.environ.pop(FRONTEND_COTUNE_ENV, None)
        for gate in GATES:
            for opt in ("O0", "-O0"):
                self.assertFalse(gate(None, opt), f"{gate.__module__} {opt}")

    def test_explicit_choice_wins_at_every_level(self) -> None:
        for gate in GATES:
            self.assertTrue(gate(True, "-O0"))
            self.assertFalse(gate(False, "-O1"))
            self.assertFalse(gate(False, "-O2"))

    def test_env_override_wins_over_level_default(self) -> None:
        os.environ[FRONTEND_COTUNE_ENV] = "0"
        for gate in GATES:
            self.assertFalse(gate(None, "-O1"))
            self.assertFalse(gate(None, "O2"))
        os.environ[FRONTEND_COTUNE_ENV] = "1"
        for gate in GATES:
            self.assertTrue(gate(None, "-O0"))
            self.assertTrue(gate(None, "O1"))


if __name__ == "__main__":
    unittest.main()
