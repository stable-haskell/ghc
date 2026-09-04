#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
from __future__ import annotations

import hashlib
import json
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

def _goal_0001_status() -> str:
    """Goal 0001's lifecycle status, read from machine-readable truth."""
    state = json.loads(
        (ROOT / "state/goal-state.json").read_text(encoding="utf-8")
    )
    return next(g["status"] for g in state["goals"] if g["id"] == "0001")

CONTRACT = ROOT / "oracle/0001/contract.json"
MATRIX = ROOT / "docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md"
PROFILE = ROOT / "profiles/initial-profile.json"
SCHEMA = ROOT / "schemas/goal-0001-experiment.schema.json"
ID_RE = re.compile(r"\b(HRP-\d+|DEAD-\d+|STACK-\d+|FFI-\d+|JVM-\d+|STOR-\d+)\b")


class Goal0001ContractTests(unittest.TestCase):
    def test_pins_match_profile(self) -> None:
        contract = json.loads(CONTRACT.read_text(encoding="utf-8"))
        profile = json.loads(PROFILE.read_text(encoding="utf-8"))
        self.assertEqual(contract["profile_id"], profile["profile_id"])
        self.assertEqual(contract["ghc_rev"], profile["ghc_rev"])
        self.assertEqual(contract["jdk_profile"], profile["jdk_profile"])
        self.assertTrue(contract["frozen_before_implementation"])

    def test_matrix_ids_match_contract(self) -> None:
        contract = json.loads(CONTRACT.read_text(encoding="utf-8"))
        ids = {c["id"] for c in contract["cases"]}
        text = MATRIX.read_text(encoding="utf-8")
        matrix_ids = set(ID_RE.findall(text))
        self.assertEqual(matrix_ids, ids)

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
        self.assertIn("NodupOnce.hs", named)
        runner = (ROOT / "scripts/run_oracle_0001.py").read_text(encoding="utf-8")
        self.assertNotIn("records_strict", runner)
        self.assertNotIn("timing_dependent_programs", runner)
        self.assertNotIn("strict_programs", runner)

    def test_contaminated_pre_freeze_capture_is_not_expected(self) -> None:
        expected = ROOT / "oracle/expected/0001/programs.json"
        evidence = (
            ROOT
            / "oracle/0001/evidence/2026-08-20T101122Z-pre-freeze-contaminated-run/programs.json"
        )
        self.assertTrue(evidence.is_file())
        # 2026-09-04: was an unconditional `assertFalse(expected.is_file())`.
        # This method's subject is NOT that the corpus is absent -- it is that
        # the contaminated pre-freeze run must never BECOME the expected
        # corpus. Applying the mechanical "skip once 0001 is active" guard here
        # would have deleted the only protection against exactly the defect the
        # method is named for, at the moment that defect first becomes
        # possible. So the check keeps running after capture, in the stronger
        # form: the corpus may exist, but it may never be the contaminated run.
        if _goal_0001_status() not in ("active", "complete"):
            self.assertFalse(expected.is_file())
        elif expected.is_file():
            self.assertNotEqual(
                hashlib.sha256(expected.read_bytes()).hexdigest(),
                hashlib.sha256(evidence.read_bytes()).hexdigest(),
                "expected corpus is the contaminated pre-freeze capture",
            )
        digest = __import__("hashlib").sha256(evidence.read_bytes()).hexdigest()
        self.assertEqual(
            digest,
            "034cc254b56062ead87bfcc1c65fdc9034557e262e57053f6626c902d0a89119",
        )
        capture = json.loads(evidence.read_text(encoding="utf-8"))
        ids = [c["id"] for c in capture["cases"]]
        self.assertIn("WeakKeyDeadCycle", ids)

    def test_hrp002_source_observes_derefweak_not_finalizer(self) -> None:
        src = (ROOT / "oracle/0001/src/WeakKeyDeadCycle.hs").read_text(encoding="utf-8")
        self.assertIn("deRefWeak", src)
        self.assertIn("mkWeak", src)
        self.assertNotIn("writeIORef cleared True", src)
        self.assertNotIn("newIORef False", src)

    def test_stack006_source_throws_after_effect_and_retries(self) -> None:
        src = (ROOT / "oracle/0001/src/NodupOnce.hs").read_text(encoding="utf-8")
        self.assertIn("throwIO", src)
        self.assertIn("evaluate", src)
        self.assertIn("try", src)
        self.assertIn("noDuplicate", src)

    def test_stack006_observation_matches_matrix(self) -> None:
        contract = json.loads(CONTRACT.read_text(encoding="utf-8"))
        case = next(c for c in contract["cases"] if c["id"] == "STACK-006")
        self.assertIn("exception after effect but before update under noDuplicate", case["required_observation"])
        self.assertIn("no duplicate effect on resume/retry", case["required_observation"])
        matrix = MATRIX.read_text(encoding="utf-8")
        self.assertIn("exception after effect but before update under noDuplicate", matrix)

    def test_src_and_evidence_are_protected(self) -> None:
        contract = json.loads(CONTRACT.read_text(encoding="utf-8"))
        protected = contract["protected_paths"]
        self.assertIn("oracle/0001/src/", protected)
        self.assertIn("oracle/0001/evidence/", protected)
        ownership = (ROOT / "docs/roadmap/FILE-OWNERSHIP.md").read_text(encoding="utf-8")
        self.assertIn("`oracle/0001/src/`", ownership)

    def test_schema_forbids_silent_oracle_keys(self) -> None:
        schema = json.loads(SCHEMA.read_text(encoding="utf-8"))
        oracle = schema["properties"]["oracle"]
        self.assertEqual(oracle.get("additionalProperties"), False)
        self.assertEqual(oracle["properties"]["network"]["const"], "disabled")
        thresholds = schema["properties"]["thresholds"]
        self.assertEqual(thresholds.get("additionalProperties"), False)
        contract = json.loads(CONTRACT.read_text(encoding="utf-8"))
        try:
            import jsonschema  # type: ignore
        except ImportError:
            return
        jsonschema.validate(instance=contract, schema=schema)

    def test_adversarial_review_report_digest(self) -> None:
        report = (
            ROOT
            / "oracle/0001/evidence/2026-08-20T104746Z-adversarial-review-99729b4/report.json"
        )
        self.assertTrue(report.is_file())
        digest = __import__("hashlib").sha256(report.read_bytes()).hexdigest()
        self.assertEqual(
            digest,
            "00a77e43ee4365db902441295938698a9931cd7bafb677aeb5e3488a52dd2541",
        )

    def test_runner_has_write_expected_preflight(self) -> None:
        runner = (ROOT / "scripts/run_oracle_0001.py").read_text(encoding="utf-8")
        self.assertIn("write_expected_preflight", runner)
        self.assertIn("comparable(", runner)

    def test_goal_0000_artifact_manifest_is_existing_source_manifest(self) -> None:
        state = json.loads((ROOT / "state/goal-state.json").read_text(encoding="utf-8"))
        g0 = next(g for g in state["goals"] if g["id"] == "0000")
        self.assertEqual(g0["completion_commit"], "244aa76802020e7fbbd512f602fc2c9eb187a93d")
        self.assertEqual(g0["artifact_manifest"], "sources/manifest.json")
        path = ROOT / g0["artifact_manifest"]
        self.assertTrue(path.is_file())
        digest = __import__("hashlib").sha256(path.read_bytes()).hexdigest()
        self.assertEqual(
            digest,
            "962988f652980005835396980339ceebf0f81321e89b15db930b819a6c607083",
        )

    def test_f13_binary_bind_and_expected_0001_lifecycle(self) -> None:
        # 2026-09-04: was an unconditional absence assertion. That pinned a
        # historical fact about Goal 0020 -- which was forbidden from capturing
        # Goal 0001's oracle corpus -- as a live invariant. Goal 0020 is
        # complete; capturing that corpus is Goal 0001 implementation step 3
        # and the prerequisite for its E2/E4 experiments, so the unconditional
        # form blocked the work it was never meant to block. Generalised to the
        # invariant: the corpus may exist only once Goal 0001 has started. A
        # premature capture (0001 ready or blocked) still fails here.
        if _goal_0001_status() not in ("active", "complete"):
            self.assertFalse((ROOT / "oracle/expected/0001/programs.json").is_file())
        g1 = json.loads((ROOT / "state/goal-state.json").read_text(encoding="utf-8"))
        if g1["active_goal"] == "0001":
            self.assertEqual(
                next(g["status"] for g in g1["goals"] if g["id"] == "0001"),
                "active",
            )
        goal = next(g for g in g1["goals"] if g["id"] == "0001")
        # 2026-09-03: was `self.assertEqual(goal["status"], "blocked")`.
        # That froze a snapshot: Goal 0001 is blocked *because* Goal 0020 is
        # incomplete, and the pin could not distinguish a legitimate
        # transition (0020 complete, its AC requires 0001 -> ready) from a
        # premature one. Generalised to the invariant it was protecting, which
        # is strictly stronger -- 0001 may only be ready once 0020 is complete,
        # and may never be active. A future premature transition still fails.
# SUPERSEDED 2026-09-04: the 'may never be active' clause above is no
# longer in force -- see the 2026-09-04 note below. The rest stands.
        g20 = next(g for g in g1["goals"] if g["id"] == "0020")
        # 2026-09-04: was an unconditional `may never be active`. That was the
        # second snapshot pin on this line. The 2026-09-03 generalisation
        # correctly replaced a `blocked` pin because it could not distinguish a
        # legitimate transition from a premature one -- but `never active`
        # inherits the same flaw one level up: Goal 0001 must eventually become
        # active or it can never be worked on. Goal 0020's own forbidden list
        # scoped "No Goal 0001 activation" to Goal 0020's execution, and Goal
        # 0020 is complete. Generalised to the invariant being protected: 0001
        # may be active only once 0020 is complete AND its frozen criteria and
        # interface/ownership map are committed. A premature activation still
        # fails.
        if goal["status"] == "active":
            self.assertEqual(g20["status"], "complete")
            self.assertTrue(
                (ROOT / "oracle/0001/evidence/2026-09-04T120000Z-0001-activation-freeze-and-map" / "FREEZE-CRITERIA.md").is_file(),
                "0001 active without committed frozen criteria",
            )
            self.assertTrue(
                (ROOT / "oracle/0001/evidence/2026-09-04T120000Z-0001-activation-freeze-and-map" / "INTERFACE-OWNERSHIP-MAP.md").is_file(),
                "0001 active without committed interface/ownership map",
            )
        # 2026-09-04 (revised): stating the invariant directly instead of
        # enumerating post-0020 phases. The enumeration form was itself a
        # snapshot: `complete` and `failed-gate` are both live values of the
        # status enum for a hard gate, and both fell into the `else` and
        # asserted "blocked". That would have gone red the day Goal 0001
        # finished -- re-creating, one status later, the exact loop this
        # change exists to end. `blocked` is the ONLY status permitted while
        # 0020 is incomplete; every other value is legal once it is complete.
        if g20["status"] != "complete":
            self.assertEqual(goal["status"], "blocked")
        self.assertIn("0020", goal["depends_on"])
        measurements = json.loads(
            (
                ROOT
                / "oracle/0001/evidence/2026-08-20T110000Z-native-ghc-provenance-f13/measurements.json"
            ).read_text(encoding="utf-8")
        )
        self.assertTrue(measurements["not_a_binary_bind_to_ghc_rev"])
        self.assertEqual(
            measurements["facts"]["oracle_binary"]["project_git_commit_id"],
            "GIT_COMMIT_ID",
        )
        self.assertNotIn(
            "2c2ebfa8",
            measurements["facts"]["oracle_binary"]["project_git_commit_id"],
        )


if __name__ == "__main__":
    unittest.main()
