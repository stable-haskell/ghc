# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Wave 21-22 repair slice.

``job-0038`` on ``darwin-5`` surfaced four non-CLI Wave 21-22 compiler checks
still failing on ``master``. Root causes split into one genuine TMC/codegen
defect and three evolved-pipeline pins reconciled without weakening:

* ``Wave21`` (genuine defect): TMC destination-passing builds ``2``-ref
  constructors as ``Con.TmcR2`` twins, but generated constructor field reads
  (``Codegen.readFields``) emitted an unconditional ``checkcast Con$R2``,
  so any TMC-built list crashed ordinary consumers with
  ``ClassCastException: Con$TmcR2 cannot be cast to Con$R2`` (TMC off makes
  the check pass; the check's fixtures are ordinary JSTG the production
  pipeline must handle). ``readFields`` now keeps the ``R2`` fast path
  bit-identical and reads twins through the ``Con.ref(int)`` virtual.
* ``Wave21_5`` (stale pin): the ``-O2`` ``SpeculativeIsLoopLowering``
  promotion renamed the unboxed int xor to ``xorI#`` codebase-wide
  (``IntFamily``, ``JvmDirectWorkerLowering``, ``OptimisticEval``,
  ``Primops``, ``PureWorkerLowering``); the check still pinned ``xorInt#``.
* ``Wave22A`` tak (evolved shape): W24 ``$jvmDirect`` speculation wraps each
  nested non-tail call in a guard plus a twin, so the ``$direct`` body
  legitimately exceeds the pre-speculation ``FreqInlineSize`` (325B) budget
  while the immediate-return gate still refuses every site (zero
  ``popFrame``) and the twin commits productively. The absolute bound now
  pins the speculation-off legacy shape; the default shape is pinned
  structurally plus run-exact (``tak(18,12,6) == 18``).
* ``Wave22B`` caf indy (evolved optimizer): default-on grin points-to
  devirt folds the kernel's manifest ``dict`` CAF to its value before any
  CAF load reaches codegen, leaving the ``CafBootstrap`` indy emission
  unexercised. The mechanism legs pin devirt off; the default pipeline
  stays covered by ``linkAndRun``.

Scope: static pins over the repaired sources. Runtime proof is the checks
themselves (``make compiler-test-build-fast`` plus each named check with
``-Xmx1g``); no new product flags.
"""

from __future__ import annotations

import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CHECKS = ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
COMPILER_SRC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
OPT_SRC = COMPILER_SRC / "opt"


def read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def check_src(name: str) -> str:
    return read(CHECKS / name)


class Wave2122RegressionTests(unittest.TestCase):
    """Regression leg: the exact stale expectations are gone."""

    def test_wave21_readfields_no_longer_checkcasts_twins(self) -> None:
        text = read(COMPILER_SRC / "Codegen.java")
        self.assertIn("CD_CON_TMCR2", text)
        self.assertIn("tmcSlow", text)

    def test_wave21_5_old_xor_spelling_gone(self) -> None:
        text = check_src("Wave21_5SwitchPointAndBigNatFixCheck.java")
        self.assertNotIn('"xorInt#"', text,
                         "regression: pin still uses the retired xorInt# spelling")

    def test_wave22a_absolute_tak_bound_on_defaults_gone(self) -> None:
        text = check_src("Wave22APromotedIsoAndBootCotuneCheck.java")
        self.assertNotIn('"w22c-irc-tak-size-pin"', text,
                         "regression: absolute bound still applied to the speculated shape")

    def test_wave22b_caf_legs_isolate_devirt(self) -> None:
        text = check_src("Wave22BCrossModuleAndCondyCheck.java")
        self.assertIn("withGrin(false", text)


class Wave2122PositiveTests(unittest.TestCase):
    """Positive leg: the repaired behavior is pinned."""

    def test_wave21_twin_read_keeps_r2_fast_path(self) -> None:
        text = read(COMPILER_SRC / "Codegen.java")
        self.assertIn("TMC transparency", text)
        self.assertIn("shape == Con.Shape.R2", text)
        self.assertIn("invokevirtual(CD_CON, \"ref\"", text)
        twin = read(COMPILER_SRC / "JvmDirectWorkerLowering.java")
        self.assertIn("mirrors Codegen.readFields", twin)
        self.assertIn("Codegen.CD_CON_TMCR2", twin)
        self.assertIn("invokevirtual(Codegen.CD_CON, \"ref\"", twin)

    def test_wave21_tmc_still_on_by_default(self) -> None:
        text = read(COMPILER_SRC / "TmcLowering.java")
        self.assertIn('"ghcjvm.codegen.tmc", "true"', text)

    def test_wave21_5_register_loop_pins_current_xor(self) -> None:
        text = check_src("Wave21_5SwitchPointAndBigNatFixCheck.java")
        self.assertIn('"xorI#"', text)
        self.assertIn("w21.5: register loop uses unboxed xor", text)

    def test_wave22a_tak_gate_and_legacy_bound_pinned(self) -> None:
        text = check_src("Wave22APromotedIsoAndBootCotuneCheck.java")
        self.assertIn("w22c-irc-tak-no-popframe", text)
        self.assertIn("w22c-irc-tak-legacy-size-pin", text)
        self.assertIn("FreqInlineSize <= 325B", text)

    def test_wave22a_tak_speculation_shape_and_exactness_pinned(self) -> None:
        text = check_src("Wave22APromotedIsoAndBootCotuneCheck.java")
        self.assertIn("w22c-irc-tak-jvmdirect-twin", text)
        self.assertIn("w22c-irc-tak-speculation-guards", text)
        self.assertIn("w22c-irc-tak-runs", text)
        self.assertIn("tak(18,12,6)", text)

    def test_wave22b_caf_indy_mechanism_still_pinned(self) -> None:
        text = check_src("Wave22BCrossModuleAndCondyCheck.java")
        self.assertIn("w22b: caf emits indy", text)
        self.assertIn("w22b: both emits caf indy", text)
        self.assertIn("w22b: caf passes loader", text)


class Wave2122NegativeTests(unittest.TestCase):
    """Negative leg: fail-closed behavior and flag discipline hold."""

    def test_wave21_twin_branch_scoped_to_r2(self) -> None:
        text = read(COMPILER_SRC / "Codegen.java")
        self.assertIn("tmcTwin && live > 0", text,
                      "negative: twin slow path must not fire for non-R2 or field-free reads")

    def test_wave21_fix_adds_no_product_flag(self) -> None:
        # No new system-property knob: the twin path is unconditional. (The
        # flag-sprawl audit itself fails on unregistered flags, so the
        # absence of a new flag is enforced there rather than by naming a
        # hypothetical flag string here, which the audit would count.)
        text = read(COMPILER_SRC / "Codegen.java")
        self.assertIn("boolean tmcTwin = shape == Con.Shape.R2", text)

    def test_wave21_tmc_still_refuses_non_spine_shapes(self) -> None:
        text = read(COMPILER_SRC / "TmcLowering.java")
        self.assertIn("not-tmc: no spine arm", text)
        self.assertIn("not-tmc: body is not a case", text)

    def test_wave22a_legacy_leg_restores_jvmdirect_flag(self) -> None:
        text = check_src("Wave22APromotedIsoAndBootCotuneCheck.java")
        self.assertIn('restoreProp("ghcjvm.codegen.jvmDirect", jvmDirectSaved)', text)

    def test_wave22b_grin_isolation_restores_flag(self) -> None:
        text = check_src("Wave22BCrossModuleAndCondyCheck.java")
        self.assertIn(
            'setOrClear("ghcjvm.codegen.grinPointsToEvalDevirt", old)', text)


if __name__ == "__main__":
    unittest.main()
