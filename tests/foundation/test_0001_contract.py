#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
from __future__ import annotations

import json
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CONTRACT = ROOT / "oracle/0001/contract.json"
MATRIX = ROOT / "docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md"
PROFILE = ROOT / "profiles/initial-profile.json"


class Goal0001ContractTests(unittest.TestCase):
    def test_pins_match_profile(self) -> None:
        contract = json.loads(CONTRACT.read_text(encoding="utf-8"))
        profile = json.loads(PROFILE.read_text(encoding="utf-8"))
        self.assertEqual(contract["profile_id"], profile["profile_id"])
        self.assertEqual(contract["ghc_rev"], profile["ghc_rev"])
        self.assertEqual(contract["jdk_profile"], profile["jdk_profile"])
        self.assertTrue(contract["frozen_before_implementation"])

    def test_matrix_ids_are_frozen(self) -> None:
        contract = json.loads(CONTRACT.read_text(encoding="utf-8"))
        ids = {c["id"] for c in contract["cases"]}
        text = MATRIX.read_text(encoding="utf-8")
        matrix_ids = set(re.findall(r"\b(HRP-\d+|DEAD-\d+|STACK-\d+|FFI-\d+|JVM-\d+)\b", text))
        self.assertTrue(matrix_ids.issubset(ids), matrix_ids - ids)

    def test_named_oracle_sources_exist(self) -> None:
        contract = json.loads(CONTRACT.read_text(encoding="utf-8"))
        for case in contract["cases"]:
            prog = case.get("oracle_program")
            if not prog:
                continue
            path = ROOT / "oracle/0001/src" / prog
            self.assertTrue(path.is_file(), path)

    def test_seeds_are_integers(self) -> None:
        contract = json.loads(CONTRACT.read_text(encoding="utf-8"))
        for name, value in contract["seeds"].items():
            self.assertIsInstance(value, int, name)

    def test_no_silent_program_exclusions(self) -> None:
        contract = json.loads(CONTRACT.read_text(encoding="utf-8"))
        oracle = contract["oracle"]
        self.assertNotIn("strict_programs", oracle)
        self.assertNotIn("timing_dependent_programs", oracle)
        named = [
            case["oracle_program"]
            for case in contract["cases"]
            if case.get("oracle_program")
        ]
        self.assertIn("WeakKeyDeadCycle.hs", named)
        runner = (ROOT / "scripts/run_oracle_0001.py").read_text(encoding="utf-8")
        self.assertNotIn("records_strict", runner)
        self.assertNotIn("timing_dependent_programs", runner)
        self.assertNotIn("strict_programs", runner)

    def test_contaminated_pre_freeze_capture_is_not_expected(self) -> None:
        expected = ROOT / "oracle/expected/0001/programs.json"
        self.assertFalse(expected.is_file())
        evidence = (
            ROOT
            / "oracle/0001/evidence/2026-08-20T101122Z-pre-freeze-contaminated-run/programs.json"
        )
        self.assertTrue(evidence.is_file())
        digest = __import__("hashlib").sha256(evidence.read_bytes()).hexdigest()
        self.assertEqual(
            digest,
            "034cc254b56062ead87bfcc1c65fdc9034557e262e57053f6626c902d0a89119",
        )
        capture = json.loads(evidence.read_text(encoding="utf-8"))
        ids = [c["id"] for c in capture["cases"]]
        self.assertIn("WeakKeyDeadCycle", ids)


if __name__ == "__main__":
    unittest.main()
