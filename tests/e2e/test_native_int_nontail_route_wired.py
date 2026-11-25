# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Static wiring guard: the frozen v1.11 non-tail route is WIRED.

Select with:
  python3 -B -m unittest -v test_native_int_nontail_route_wired

Pure offline source controls only: no GHC, no JVM, no network, no build.
This test does not duplicate Luna's E2E pipeline file
(`test_native_int_nontail_call_pipeline.py`, owned by the BUSY Luna E2E
author and never edited here). It verifies the frozen route contract
from `docs/v111-production-interface.md` is actually wired into the
Java consumer: `Codegen.entryFrame`/`frameReceipt` exist with their
exact shapes, the `PlanFrame111` half-replay split
(`entryTarget`/`replayEntry`/`replayResume`) exists, the single-word
fixture still prints 42 through the NOINLINE `rawCaller`/`rawCallee`
workers, the signed/overflow matrix fixtures are present, and the
`non-tail-call-replay-receipt-v1` receipt schema covers both
Haskell-owned bodies.
"""
from __future__ import annotations

import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
PLAN_FRAME = ROOT / "jvm/compiler/src/ghcjvm/compiler/plan/PlanFrame111.java"
FIXTURE_ROOT = ROOT / "native-hs/plan/fixtures/plan-int-nontail-call"
INTERFACE_DOC = ROOT / "docs/v111-production-interface.md"

ENTRY_FRAME_SIG = "void entryFrame(Ident fn, Closure cl, String sidecarJson) throws Failure"
FRAME_RECEIPT_SIG = "byte[] frameReceipt(byte[] cls)"
RECEIPT_KEY = "non-tail-call-replay-receipt-v1"
WORKER_SOURCE = (
    "{-# NOINLINE rawCallee #-}\n"
    "rawCallee :: Int# -> Int#\n"
    "rawCallee y = y +# 1#\n\n"
    "{-# NOINLINE rawCaller #-}\n"
    "rawCaller :: Int# -> Int# -> Int#\n"
    "rawCaller x y = case rawCallee y of r -> x +# r\n"
)


def _entry_frame_region() -> str:
    codegen = CODEGEN.read_text()
    start = codegen.index(ENTRY_FRAME_SIG)
    end = codegen.index(FRAME_RECEIPT_SIG, start)
    return codegen[start:end]


class EntryFrameWired(unittest.TestCase):
    def test_entryFrame_signature(self) -> None:
        self.assertIn(ENTRY_FRAME_SIG, CODEGEN.read_text())

    def test_entryFrame_replays_both_halves(self) -> None:
        region = _entry_frame_region()
        self.assertIn("PlanFrame111.entryTarget(pair)", region)
        self.assertIn("PlanFrame111.replayEntry(", region)
        self.assertIn("PlanFrame111.replayResume(", region)
        # Corrected consumer: the resume kind maps mechanically from the
        # supplied resume Info and the block is explicitly caller-owned.
        self.assertIn("newBlock(resumeKind", region)
        self.assertIn('return>", fn)', region)

    def test_entryFrame_never_returnBlock_for_resume(self) -> None:
        self.assertNotIn("returnBlock", _entry_frame_region())

    def test_frameReceipt_shape(self) -> None:
        self.assertIn(FRAME_RECEIPT_SIG, CODEGEN.read_text())

    def test_frameReceipt_null_unless_both_halves_replayed(self) -> None:
        codegen = CODEGEN.read_text()
        start = codegen.index(FRAME_RECEIPT_SIG)
        region = codegen[start:start + 2000]
        self.assertIn("!replayedFrameEntry || !replayedFrameResume", region)
        self.assertIn("return null", region)
        self.assertIn("PlanFrame111.receipt(", region)

    def test_frameReceipt_schema_keys(self) -> None:
        codegen = CODEGEN.read_text()
        start = codegen.index(FRAME_RECEIPT_SIG)
        region = codegen[start:start + 3000]
        for key in (
            "class_sha256",
            "emitted_class",
            RECEIPT_KEY,
            "plan_sha256",
            "replay",
            "entry_block",
            "resume_block",
        ):
            self.assertIn(key, region)


class PlanFrameSplit(unittest.TestCase):
    def test_entryTarget_signature(self) -> None:
        self.assertIn(
            "public static Plan.TailTarget entryTarget(FramePair pair)",
            PLAN_FRAME.read_text(),
        )

    def test_replayEntry_signature(self) -> None:
        source = PLAN_FRAME.read_text()
        start = source.index("public static void replayEntry(")
        params = " ".join(source[start:start + 300].split())
        self.assertIn(
            "CodeBuilder cb, FramePair pair, Plan.ResolvedTarget callee, "
            "int resumeInfoLabel",
            params,
        )

    def test_replayResume_signature(self) -> None:
        source = PLAN_FRAME.read_text()
        start = source.index("public static void replayResume(")
        params = " ".join(source[start:start + 300].split())
        self.assertIn(
            "CodeBuilder cb, FramePair pair, Plan.ResolvedTarget callee, "
            "int resumeInfoLabel",
            params,
        )

    def test_both_halves_verify_whole_pair(self) -> None:
        source = PLAN_FRAME.read_text()
        for method in ("replayEntry(", "replayResume("):
            start = source.index("public static void " + method)
            self.assertIn("checkContext(", source[start:start + 1500])


class Fixtures(unittest.TestCase):
    def test_single_word_prints_42_through_workers(self) -> None:
        text = (FIXTURE_ROOT / "single-word/Main.hs").read_text()
        self.assertIn(WORKER_SOURCE, text)
        self.assertIn("print (I# (rawCaller 20# 21#))", text)
        # rawCallee 21 = 22; rawCaller 20 22 = 42.
        self.assertEqual(20 + (21 + 1), 42)

    def test_matrix_and_signed_overflow_fixtures_present(self) -> None:
        for name in ("input-matrix", "overflow", "left-negative", "right-negative"):
            with self.subTest(fixture=name):
                text = (FIXTURE_ROOT / name / "Main.hs").read_text()
                self.assertIn(WORKER_SOURCE, text)

    def test_overflow_fixture_covers_word_boundaries(self) -> None:
        text = (FIXTURE_ROOT / "overflow/Main.hs").read_text()
        self.assertIn("9223372036854775807", text)
        self.assertIn("-9223372036854775808", text)

    def test_matrix_fixture_covers_signed_rows(self) -> None:
        text = (FIXTURE_ROOT / "input-matrix/Main.hs").read_text()
        self.assertIn("inputs :: [(Int, Int)]", text)
        self.assertIn("(20, 21)", text)
        self.assertIn("(7, -9)", text)
        self.assertIn("(-7, 9)", text)
        self.assertIn("main = mapM_ emit inputs", text)


class ReceiptSchema(unittest.TestCase):
    def test_receipt_key_wired_through_frameReceipt(self) -> None:
        self.assertIn(RECEIPT_KEY, CODEGEN.read_text())
        self.assertIn(RECEIPT_KEY, INTERFACE_DOC.read_text())

    def test_ownership_receipt_covers_both_bodies(self) -> None:
        source = PLAN_FRAME.read_text()
        start = source.index("public static String receipt(FramePair pair)")
        region = source[start:start + 3000]
        self.assertIn("non-tail-call-ownership-v1", region)
        self.assertIn("GATE_V111", region)
        # Both Haskell-owned halves feed the receipt: the entry half
        # (linkage, doc/source hashes, worker) and the resume half
        # (leading return_point label).
        self.assertIn("pair.entry()", region)
        self.assertIn("pair.resume()", region)
        self.assertIn("entryCallee(", region)
        self.assertIn("resumeLeadLabel(", region)
        for key in (
            "callee",
            "classEntry",
            "docHash",
            "method",
            "owner",
            "reserve",
            "refs",
            "words",
            "resume",
            "label",
            "result",
            "srcHash",
            "worker",
            "module",
            "name",
            "ns",
            "unit",
        ):
            self.assertIn(key, region)
        # Canonical sorted-key order, pinned through first occurrences
        # that are unambiguous at the top level (nested objects reuse
        # names such as "method", so those are covered by the
        # existence checks above rather than by ordering).
        ordered = (
            "docHash",
            "GATE_V111",
            "non-tail-call-ownership-v1",
            "RESERVE_REFS",
            "RETURN_STATUS",
            "srcHash",
            "entry.worker()",
        )
        positions = [region.index(anchor) for anchor in ordered]
        self.assertEqual(positions, sorted(positions))


class RouteSelectionWired(unittest.TestCase):
    BRIDGE = ROOT / "jvm/compiler/src/ghcjvm/compiler/FrameBridge.java"
    MAIN = ROOT / "jvm/compiler/src/ghcjvm/compiler/Main.java"
    PLAN_AUTO = ROOT / "native-hs/plan/NativePlanAuto.hs"
    SOURCE_TO_JAR = ROOT / "native-hs/native-driver/SourceToJar.hs"
    MAKEFILE = ROOT / "Makefile"

    def test_frame_bridge_selection(self) -> None:
        bridge = self.BRIDGE.read_text()
        self.assertIn(
            'FRAME_PATH = "META-INF/ghcjvm/non-tail-frame-plan.json"', bridge
        )
        self.assertIn(
            'FRAME_RECEIPT_PATH = "META-INF/ghcjvm/non-tail-frame-plan-receipt.json"',
            bridge,
        )
        self.assertIn(' + ".frame.json"', bridge)
        self.assertIn("PlanFrame111.decode(", bridge)
        self.assertIn("PlanFrame111.verify(pair)", bridge)
        self.assertIn("doc hash mismatch (stale sidecar)", bridge)
        self.assertIn("requireOneBinding(docBytes,", bridge)
        self.assertIn("public static boolean matches(Selected sel,", bridge)

    def test_codegen_dispatches_frame_lane(self) -> None:
        codegen = CODEGEN.read_text()
        self.assertIn("FrameBridge.matches(frameSel,", codegen)
        self.assertIn("entryFrame(b.binder().id(), cl,", codegen)
        self.assertIn("frameSel.frameBytes()", codegen)
        self.assertIn("frame and another sidecar both present", codegen)
        self.assertIn("collection and another sidecar both present", codegen)
        self.assertIn("FrameBridge.Selected frameSel", codegen)

    def test_main_embeds_frame_receipt(self) -> None:
        main = self.MAIN.read_text()
        self.assertIn("FrameBridge.select(docPath, docBytes)", main)
        self.assertIn("cg.frameReceipt(cls)", main)
        self.assertIn("FrameBridge.FRAME_RECEIPT_PATH", main)
        self.assertIn("FrameBridge.FRAME_PATH", main)
        self.assertIn("frameSel.frameBytes()", main)
        self.assertIn("frame receipt without a frame selection", main)
        self.assertIn("but no substitution was emitted", main)
        self.assertIn("(frameReceipt == null ? 0 : 1)", main)

    def test_haskell_frame_decision(self) -> None:
        auto = self.PLAN_AUTO.read_text()
        self.assertIn("FrameDecision", auto)
        self.assertIn("FrameSelected WorkerIdent String", auto)
        self.assertIn("decideFrameDoc ::", auto)
        self.assertIn("attemptFrameSidecar ::", auto)
        self.assertIn("projectIntNonTailCallFrameSidecar", auto)
        self.assertIn("decodeNonTailCallPlan", auto)
        self.assertIn("[OutsideNativeIR] -> FrameSelected", auto)

    def test_haskell_frame_production_flow(self) -> None:
        source = self.SOURCE_TO_JAR.read_text()
        self.assertIn("SelectedFrame WorkerIdent String", source)
        self.assertIn("frameSidecarFor :: FilePath -> FilePath", source)
        self.assertIn('++ ".frame.json"', source)
        self.assertIn("writeFrameSidecar :: FilePath -> String", source)
        self.assertIn("single-plan and frame sidecars cannot coexist", source)
        self.assertIn("collection and frame sidecars cannot coexist", source)
        self.assertIn("Auto.FrameSelected worker sidecar", source)
        self.assertIn("automatic frame selection refused", source)
        self.assertIn("frame lane conflicts with the selected lane", source)

    def test_make_closures_reach_frame_modules(self) -> None:
        make = self.MAKEFILE.read_text()
        self.assertIn("-inative-hs/plan", make)
        self.assertNotIn("-inative-hs/plan-int-nontail-frame", make)
        self.assertNotIn("-inative-hs/plan-int-nontail-call", make)


if __name__ == "__main__":
    unittest.main()
