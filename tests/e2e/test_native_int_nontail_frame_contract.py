# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Static freeze guard for the Goal29 v1.11 single-word non-tail frame seam.

Select with:
  python3 -B -m unittest -v test_native_int_nontail_frame_contract

Pure offline source controls only: no GHC, no JVM, no network, no build.
The compiled Haskell checks (native-int-nontail-call-shape-check-build,
native-int-nontail-frame-check-build) and any JVM execution stay UNRUN
here; Root owns that qualification. This test pins the exact frozen
surface -- constructor, JSON op names/keys/labels, paths, retained
capture digests, and the Haskell/Java literal agreement -- so consumers
can depend on it before the compiled legs run.
"""
from __future__ import annotations

import hashlib
import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CALL_DIR = ROOT / "native-hs/plan-int-nontail-call"
FRAME_DIR = ROOT / "native-hs/plan-int-nontail-frame"
MODEL = ROOT / "native-hs/plan-model/PlanModel.hs"
LOWER = ROOT / "native-hs/plan-model/PlanLower.hs"
JAVA_PLAN = ROOT / "jvm/compiler/src/ghcjvm/compiler/plan/Plan.java"
MAKEFILE = ROOT / "Makefile"

CAPTURE_BYTES = 8713
CAPTURE_SHA = "05eb6b0697c3cc84f15cf08bf7e6919d10d9506f25e159a9d170fc30e53b87ea"
SOURCE_SHA = "c331f0d5b423b5c4ecf9e288543e50e147cc2f96d8457b9f5760352c73a02aed"
HELPER_SHA = "596db6747a2adff422d71a7d5e3c99e1ae4ad561bd1c346bb9604cdeb891f4d3"
CHECKER_SHA = "21d9527520a44c84ce2083182eadeccde92b28a31ee6947c50b8864b76f5b1e3"
PROVENANCE_SHA = "6b00964dc805fe7c0412e74ec7bc0e02ba7db3d9b290b7ed8e323499c8ac818f"

FRAME_OPS = [
    "reserve",
    "reserve_failed",
    "push_w",
    "push_info",
    "pop_info",
    "pop_w",
    "get_callee_info",
    "resume_info",
]


def sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


class RetainedCapture(unittest.TestCase):
    def test_capture_bytes_and_digest(self) -> None:
        fixture = CALL_DIR / "fixtures/single-word/Main.jstg.json"
        self.assertEqual(fixture.stat().st_size, CAPTURE_BYTES)
        self.assertEqual(sha256(fixture), CAPTURE_SHA)

    def test_capture_holds_caller_and_callee(self) -> None:
        fixture = CALL_DIR / "fixtures/single-word/Main.jstg.json"
        doc = json.loads(fixture.read_text())
        names = [
            bind["binder"]["id"]["name"]
            for item in doc["bindings"]
            if item.get("kind") == "bind"
            for bind in item["binds"]
        ]
        self.assertIn("rawCaller", names)
        self.assertIn("rawCallee", names)

    def test_source_and_matcher_digests(self) -> None:
        self.assertEqual(sha256(CALL_DIR / "fixtures/single-word/Main.hs"), SOURCE_SHA)
        self.assertEqual(sha256(CALL_DIR / "IntNonTailCallShape.hs"), HELPER_SHA)
        self.assertEqual(sha256(CALL_DIR / "IntNonTailCallShapeCheck.hs"), CHECKER_SHA)
        self.assertEqual(
            sha256(CALL_DIR / "fixtures/single-word/PROVENANCE.md"), PROVENANCE_SHA
        )


class FrozenSurface(unittest.TestCase):
    def test_gate_and_kind_literals(self) -> None:
        model = MODEL.read_text()
        lower = LOWER.read_text()
        frame = (FRAME_DIR / "IntNonTailCallFrame.hs").read_text()
        self.assertIn('planGateV111 = "native-plan-v1.11"', model)
        self.assertIn("aGate = planGateV111", lower)
        self.assertIn('frameKind = "non-tail-call-frame-v1"', frame)
        self.assertIn('frameEntryLabel = "entry"', frame)
        self.assertIn('frameResumeLabel = "return_point"', frame)
        self.assertIn(
            "projectIntNonTailCallFrame :: WantedWorker -> MethodSpec -> String -> String",
            frame,
        )

    def test_frame_op_json_names(self) -> None:
        model = MODEL.read_text()
        for op in FRAME_OPS:
            self.assertIn(f'"{op}"', model)
        self.assertIn('("op", PStr "reserve")', model)
        self.assertIn('("op", PStr "get_callee_info")', model)
        self.assertIn('("label", PStr name), ("op", PStr "resume_info")', model)
        self.assertIn('decodeOpBody "reserve"', model)
        self.assertIn('decodeOpBody "get_callee_info"', model)
        self.assertIn('decodeOpBody "resume_info"', model)

    def test_frozen_template_markers(self) -> None:
        model = MODEL.read_text()
        frame = (FRAME_DIR / "IntNonTailCallFrame.hs").read_text()
        for marker in ('"entry"', '"return_point"', '"reserve_failed"', '"entry_ok"'):
            self.assertIn(marker, model)
            self.assertIn(marker.strip('"'), frame)
        self.assertIn("OReserve 1 1", model)
        self.assertIn("OLdcInt 0, OIReturn", model)
        self.assertIn("OLdcInt 2, OIReturn", model)

    def test_make_targets_and_registry(self) -> None:
        make = MAKEFILE.read_text()
        for target in (
            "native-int-nontail-call-shape-check-build",
            "native-int-nontail-frame-check-build",
        ):
            self.assertIn(target + ":", make)
            self.assertIn(target, make.split(".NOTPARALLEL:", 1)[1])
        self.assertIn(
            "native-hs/plan-int-nontail-frame/IntNonTailCallFrameCheck.hs", make
        )
        self.assertIn(
            "native-hs/plan-int-nontail-call/IntNonTailCallShapeCheck.hs", make
        )


class HaskellJavaConsistency(unittest.TestCase):
    def test_shared_wire_literals_agree(self) -> None:
        model = MODEL.read_text()
        java = JAVA_PLAN.read_text()
        for literal in (
            "(Lghcjvm/rts/Fiber;)I",
            "mplan-blockInt-v1",
        ):
            self.assertIn(literal, model)
            self.assertIn(literal, java)

    def test_shared_limits_agree(self) -> None:
        model = MODEL.read_text()
        java = JAVA_PLAN.read_text()
        self.assertIn("limitMaxSlots = 16", model)
        self.assertIn("LIMIT_MAX_SLOTS = 16", java)
        self.assertIn("limitMaxInstructions = 64", model)
        self.assertIn("LIMIT_MAX_INSTRUCTIONS = 64", java)
        self.assertIn("limitMaxLabels = 16", model)
        self.assertIn("LIMIT_MAX_LABELS = 16", java)

    def test_v111_fails_closed_in_java(self) -> None:
        java = JAVA_PLAN.read_text()
        self.assertNotIn("native-plan-v1.11", java)
        self.assertNotIn("GATE_V111", java)
        for op in FRAME_OPS:
            self.assertNotIn(f'"{op}"', java)


if __name__ == "__main__":
    unittest.main()
