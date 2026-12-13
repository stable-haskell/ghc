# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Wave repair slice.

Census (``job-0022`` on ``darwin-5``) plus follow-up runs surfaced nine
concrete standalone ``ghcjvm.compiler`` check failures on ``master``.
Root causes split into genuine pipeline evolution (reconciled in the
checks, never by weakening a threshold) and one stale-fixture pair:

* ``Wave34T`` pass order: ``enum-fold-fusion`` joined the default
  optimizer list (rem-p2-perf-sub2x promotion). Check now pins the full
  evolved order plus the TMC-after-fold and enum-fold-placement
  invariants.
* ``Wave28FS3E`` inline-loop-worker: green on ``master`` (rec-group
  harvest, ``d579bf690``); pinned here so it stays green.
* ``Wave12`` box seam + fuel: Wave 21 Slice 1 escape-aware routing
  (escaping boxes share ``boxIntW1``/``boxCharW1``) and W24
  ``$jvmDirect`` twin duplication (per-method fuel triples). Check now
  pins the seam for escaping legs, the direct-``W1`` leg for local
  boxes, and per-method fuel hoisting.
* ``Wave4`` wide chain: frozen 64/lane admitted capacity
  (``Abi.ADMITTED_LANE_CAPACITY``) refuses 256-arg functions. Fixture
  rescaled to the widest admittable 64-word frame.
* ``Wave14`` tak/mix7: W24 guarded ``$jvmDirect`` speculation absorbs
  the recursive worker (frameless fast leg, eager fallback after prompt
  invalidation); the raw ``$pure`` convention widened to 8 non-void
  formals (Wave 23), covering 7-argument leaves.
* ``Wave33C`` Thunk taxonomy: ``Thunk$ThunkW1`` and Wave 41-02
  ``Thunk$PrimResult`` joined the sealed hierarchy (deliberate).
* ``Wave17Hotfix`` / ``Wave17Scc``: W24 ``$jvmDirect`` preemption claims
  small SCC members, so the ``scc$`` legs compile isolated
  (``ghcjvm.codegen.jvmDirect=false``); default-flag preemption is
  pinned explicitly; ``$direct``-set and box assertions reconciled to
  the escape-aware seam.
* ``Wave5``: textbook case-con folds (peephole-licm,
  constructor-specialize) dissolve the mission shapes, orphaning a
  static the pruner then correctly drops. Fixtures keep a fold-proof
  live reference (nested opaque cases); pipeline and pruner unchanged.

Scope: static pins over the repaired check sources and fixtures, in
the style of the other foundation triads. Runtime proof is the checks
themselves (``make compiler-test-build-fast`` plus each named check
with ``-Xmx1g``); no new product flags.
"""

from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CHECKS = ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
FIXTURES = ROOT / "tests/fixtures/ghcjvm/compiler" / "wave5-closure"
COMPILER_SRC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"


def read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def check_src(name: str) -> str:
    return read(CHECKS / name)


class WaveRepairRegressionTests(unittest.TestCase):
    """Regression leg: the exact stale expectations are gone."""

    def test_wave34t_old_nine_pass_list_gone(self) -> None:
        text = check_src("Wave34TTmcSlabJsonSub2xCheck.java")
        self.assertIn("w34t-pass-order", text)
        self.assertIn("forwarder-call-through", text)
        self.assertIn("w34t-enum-fold-placement", text)
        self.assertNotIn('"lambda-lift");', text,
                         "regression: pass order still pins the pre-enum-fold list")

    def test_wave4_wide_frame_rescaled_to_frozen_capacity(self) -> None:
        text = check_src("Wave4DirectCallPerfCheck.java")
        self.assertIn("private static final int WIDE_ARGS = 64;", text)
        self.assertNotIn("256-arg", text,
                         "regression: 256-arg shape still present (admission refuses it)")

    def test_wave33c_taxonomy_covers_slim_thunks(self) -> None:
        text = check_src("Wave33CSlimThunkAndOversatVoidDirectCheck.java")
        self.assertIn("Thunk$ThunkW1", text)
        self.assertIn("Thunk$PrimResult", text)
        self.assertNotIn('"ghcjvm.rts.Thunk$SingleEntry$W1R2");', text,
                         "regression: permitted set still ends at the pre-slim shape")

    def test_wave12_old_direct_box_names_gone(self) -> None:
        text = check_src("Wave12CodegenAndAllocPerfCheck.java")
        self.assertIn("escaping dynamic I# shares the cached boxIntW1 seam", text)
        self.assertIn("local dynamic I# allocates a direct Con.W1", text)
        self.assertNotIn('"w12: dynamic I# allocates a direct Con.W1"', text)
        self.assertNotIn('"w12: dynamic C# allocates a direct Con.W1"', text)
        self.assertNotIn('"w12: out-of-range I# literal allocates a direct Con.W1"', text)
        self.assertNotIn('"w12: hoisted fuel keeps field traffic bounded",', text)

    def test_wave14_old_eager_pins_gone(self) -> None:
        text = check_src("Wave14ShadowFramesAndPureWorkerCheck.java")
        self.assertIn("runs guarded $jvmDirect speculation", text)
        self.assertIn("tak fast leg pushes (almost) no frames", text)
        self.assertIn("tak eager leg materializes frames after invalidation", text)
        self.assertIn("gets one $pure worker", text)
        self.assertNotIn("keeps the eager path (no shadow guard)", text)
        self.assertNotIn('"w14: tak materializes eager frames"', text)
        self.assertNotIn("has no $pure worker (7 args exceed", text)

    def test_wave17hotfix_old_shape_pins_gone(self) -> None:
        text = check_src("Wave17HotfixCompilerCheck.java")
        self.assertIn("rewrite only removes the inlined helper $direct", text)
        self.assertIn("routes both escaping boxes through boxIntW1", text)
        self.assertIn("default flags preempt scc$ for $jvmDirect", text)
        self.assertIn('System.setProperty(jdKey, "false")', text)
        self.assertNotIn('"whf: $direct set identical with rewrite on/off"', text)
        self.assertNotIn("emits two concrete Con.W1 sites", text)

    def test_wave17scc_isolated_from_jvmdirect(self) -> None:
        text = check_src("Wave17SccSupermethodCheck.java")
        self.assertEqual(text.count("compileWithIsolated(doc, true)"), 3)
        self.assertEqual(text.count("compileWithIsolated(doc, false)"), 3)
        self.assertIn("all three b<N>$direct entries forward into scc$", text)

    def test_wave5_fixtures_keep_foldproof_references(self) -> None:
        letop = json.loads(read(FIXTURES / "W5LetOp.jstg.json"))
        flet = None
        for group in letop["bindings"]:
            for bind in group.get("binds", []):
                if bind["binder"]["id"].get("name") == "fLetCon":
                    flet = bind
        self.assertIsNotNone(flet, "regression: fLetCon missing from fixture")
        assert flet is not None
        alt = flet["rhs"]["body"]["body"]["alts"][0]
        self.assertEqual(alt["rhs"]["e"], "case",
                         "regression: fLetCon alt rhs is a bare variable use again")
        main_doc = json.loads(read(FIXTURES / "W5Main.jstg.json"))
        fuse = None
        for group in main_doc["bindings"]:
            for bind in group.get("binds", []):
                if bind["binder"]["id"].get("name") == "fStaticUse":
                    fuse = bind
        self.assertIsNotNone(fuse, "regression: fStaticUse missing from fixture")
        assert fuse is not None
        self.assertEqual(fuse["rhs"]["body"]["scrut"]["e"], "case",
                         "regression: fStaticUse scrutinee is a bare static again")


class WaveRepairPositiveTests(unittest.TestCase):
    """Positive leg: valid boundary and real-corpus behavior is pinned."""

    def test_wave34t_tmc_and_slab_pins_intact(self) -> None:
        text = check_src("Wave34TTmcSlabJsonSub2xCheck.java")
        for pin in ("w34t-tmc-after-fold", "w34t-tmc-in-default",
                    "w34t-ladder-", "w34t-nil-init-1-fastpath",
                    "w34t-json-render-parity"):
            self.assertIn(pin, text, f"positive: TMC/slab pin lost: {pin}")

    def test_wave12_seam_and_fuel_pins(self) -> None:
        text = check_src("Wave12CodegenAndAllocPerfCheck.java")
        for pin in ("escaping dynamic C# shares the cached boxCharW1 seam",
                    "in-range I# literal shares Con.boxIntW1",
                    "hoisted fuel keeps field traffic bounded per method",
                    "fuelMethods <= 4",
                    "chargeAfterSuccess"):
            self.assertIn(pin, text, f"positive: Wave12 pin lost: {pin}")

    def test_wave4_budget_pins(self) -> None:
        text = check_src("Wave4DirectCallPerfCheck.java")
        for pin in ("64-arg chain emits no direct block invokes",
                    "64-arg chain emits no tryEnterDirect",
                    "64-arg 64-chain runs to exact 7",
                    "leaves no direct depth"):
            self.assertIn(pin, text, f"positive: Wave4 pin lost: {pin}")

    def test_wave14_dual_leg_pins(self) -> None:
        text = check_src("Wave14ShadowFramesAndPureWorkerCheck.java")
        for pin in ("has no $pure worker (no status channel for unwind)",
                    "framesPushed > 100",
                    "framesPushed <= 2",
                    "touches no Fiber state",
                    "shadow-inline callers invoke $direct"):
            self.assertIn(pin, text, f"positive: Wave14 pin lost: {pin}")

    def test_wave28_inline_worker_pins_intact(self) -> None:
        text = check_src("Wave28FS3EBignumArithSub8xCheck.java")
        for pin in ("synthetic-w-fully-inlined",
                    "synthetic-big-stays-out",
                    "synthetic-no-binder-collision",
                    "fixture-inline-fires"):
            self.assertIn(pin, text, f"positive: Wave28 pin lost: {pin}")

    def test_wave5_mission_rows_present(self) -> None:
        letop_text = read(FIXTURES / "W5LetOp.jstg.json")
        main_text = read(FIXTURES / "W5Main.jstg.json")
        self.assertIn("6c657420636f6e20617267", letop_text)
        self.assertIn("73746174696320617267", main_text)
        self.assertIn("mkBoxStatic", main_text)
        check_text = check_src("Wave5OptimizedClosureCheck.java")
        for leg in ("manifest consistency", "prune walk", "program prune",
                    "pruner ghost refuses", "let-op literals"):
            self.assertIn(leg, check_text, f"positive: Wave5 leg lost: {leg}")

    def test_compilers_checks_still_wired(self) -> None:
        abi = check_src("CompilerAbiCheck.java")
        self.assertIn("Wave4DirectCallPerfCheck", abi)
        self.assertIn("Wave5OptimizedClosureCheck", abi)
        for name in ("CallSiteScalarResultCheck.java",
                     "RecGroupWorkerHarvestCheck.java"):
            self.assertTrue((CHECKS / name).is_file(), f"positive: {name} missing")


class WaveRepairNegativeTests(unittest.TestCase):
    """Negative leg: thresholds refuse instead of weakening."""

    def test_frozen_lane_capacity_still_refuses(self) -> None:
        admission = read(COMPILER_SRC / "Admission.java")
        self.assertIn("ADMITTED_LANE_CAPACITY", admission)
        self.assertIn("more arguments than registers", admission)

    def test_wave12_per_method_fuel_caps_fail_closed(self) -> None:
        text = check_src("Wave12CodegenAndAllocPerfCheck.java")
        self.assertIn("g > 3 || p > 2", text)
        self.assertIn('"ghcjvm/rts/Con", "boxInt")', text)

    def test_wave33c_taxonomy_guards_intact(self) -> None:
        text = check_src("Wave33CSlimThunkAndOversatVoidDirectCheck.java")
        self.assertIn("no Env carrier in taxonomy", text)
        self.assertIn("instance fields unchanged", text)

    def test_wave17_kill_switches_fail_closed(self) -> None:
        scc = check_src("Wave17SccSupermethodCheck.java")
        self.assertIn("disabled mode emits no scc$ method", scc)
        hotfix = check_src("Wave17HotfixCompilerCheck.java")
        self.assertIn("disabled mode emits no scc$ method", hotfix)

    def test_wave5_pruner_still_refuses_ghosts(self) -> None:
        text = check_src("Wave5OptimizedClosureCheck.java")
        self.assertIn("pruner ghost refuses", text)
        self.assertIn("dangling refs", text)
        self.assertIn("reachable binding is missing", text)

    def test_jvmdirect_default_on(self) -> None:
        support = read(ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
                       / "JvmDirectSupport.java")
        self.assertIn('System.getProperty(JVM_DIRECT_PROPERTY, "true")', support)


if __name__ == "__main__":
    unittest.main()
