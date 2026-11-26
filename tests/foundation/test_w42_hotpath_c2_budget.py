# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for WO-10-3A (Wave 42 Pass 3 Temurin C2 follow-up).

Pass 2 fused both ``Thunk.forceDirect`` body-running arms into one 531 B
``forceDirectBodySlow`` helper that HotSpot C2 can never inline at any heat
(over ``FreqInlineSize``), while GraalVM inlines it routinely -- the measured
Graal-win/C2-flat asymmetry behind the Temurin warm regression on
tak/bytestring-builder/atomic-primops-cas. Pass 3 splits the helper into a
tiny dispatch trampoline (same entry point) plus the
``forceDirectSingleEntrySlow`` / ``forceDirectUpdateSlow`` halves, mirroring
the Pass 1 ``forceApply*`` split, so C2 can inline the SingleEntry half at
hot sites. Hot loop, gates, order, return codes, and the ``FORCE_CHAIN``
protocol are unchanged.

Positive (+): every method C2 must inline on the hot force/Pap/apply paths
stays at/under 325 B, the trampoline stays tiny, both arm halves exist and
stay under budget, the dispatch structure pins hold, and settled /
SingleEntry / updating / chained forces plus flat Pap saturation still
resolve with exact pre-split end states -- all green live via
``ghcjvm.rts.Wave42HotPathC2BudgetCheck`` (default and fastRuntime modes).

Negative (-): the hot loops still run no bodies and copy no banks, the
trampoline runs no body itself, measurement of missing methods fails closed,
and null scrutinees plus disturbed stacks resolve deterministically with the
grant released and no leak.

Regression: ``Wave42HotPathC2BudgetCheck`` plus the neighboring
``Wave42DirectForceBudgetCheck`` (shares the trampoline entry point, the
FORCE_CHAIN signal, and the claim discipline),
``Wave42ApplyDirectForceBudgetCheck`` (Pass 1 split),
``Wave42PapSaturationFastpathCheck`` (devirtualized counts),
``ThunkClaimReserveFailureCheck`` (claim/reserve paths), and
``Wave20ThunkOptimisticAndUnwindCheck`` (unwind paths) stay green.

The Java check class under test is ``ghcjvm.rts.Wave42HotPathC2BudgetCheck``:
it runs live whenever a JDK plus built RTS classes are present (otherwise
those legs skip loudly instead of faking green).
"""

from __future__ import annotations

import os
import shutil
import subprocess
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_TEST = REPO_ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
NOTE_TITLE = "W42 ApplyDirect Force Budget"

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    next(iter(sorted(Path("/nix/store").glob("*-temurin-bin-25*"))), Path("")),
)


def _read(name: str, base: Path = RTS_SRC) -> str:
    return (base / name).read_text(encoding="utf-8")


def _classes_dirs() -> tuple[Path, Path] | None:
    for cand in (
        REPO_ROOT / ".build" / "jvm",
        Path("/tmp/wo-w42-size"),
    ):
        rts = cand / "rts"
        tst = cand / "rts-test"
        if (rts / "ghcjvm" / "rts" / "Fiber.class").exists() and (
            tst / "ghcjvm" / "rts" / "Wave42HotPathC2BudgetCheck.class"
        ).exists():
            return (rts, tst)
    return None


def _run_java_check(
    rts: Path, tst: Path, main: str, fast: bool = False
) -> subprocess.CompletedProcess[str]:
    java = Path(str(JAVA_HOME)) / "bin" / "java" if JAVA_HOME else Path("java")
    cmd = [str(java)]
    if fast:
        cmd.append("-Dghcjvm.fastRuntime=true")
    cmd += ["-cp", str(rts) + os.pathsep + str(tst), main]
    return subprocess.run(
        cmd,
        capture_output=True,
        text=True,
        timeout=300,
    )


class Pass3SourcesPresent(unittest.TestCase):
    """Positive (+): the Pass-3 split exists with the required shape."""

    def test_sources_exist(self) -> None:
        self.assertTrue((RTS_TEST / "Wave42HotPathC2BudgetCheck.java").is_file())

    def test_note_extended_with_pass3(self) -> None:
        text = _read("Thunk.java")
        self.assertIn("Note [" + NOTE_TITLE + "]", text)
        self.assertIn("Pass 3", text)
        self.assertIn("forceDirectSingleEntrySlow", text)
        self.assertIn("forceDirectUpdateSlow", text)

    def test_see_note_references(self) -> None:
        self.assertIn("See Note [" + NOTE_TITLE + "]", _read("Thunk.java"))
        self.assertIn(
            "See Note [" + NOTE_TITLE + "]",
            _read("Wave42HotPathC2BudgetCheck.java", RTS_TEST),
        )

    def test_required_members(self) -> None:
        thunk = _read("Thunk.java")
        for token in (
            "forceDirectBodySlow",
            "forceDirectSingleEntrySlow",
            "forceDirectUpdateSlow",
            "FORCE_CHAIN",
            "forceApplySingleEntrySlow",
            "forceApplyUpdateSlow",
        ):
            self.assertIn(token, thunk, token)
        check = _read("Wave42HotPathC2BudgetCheck.java", RTS_TEST)
        # Budget pins are emitted via budgetAtMost(table, descriptor, label):
        # assert the literal descriptor keys plus the literal check names.
        for token in (
            "forceDirect(Lghcjvm/rts/Fiber;Ljava/lang/Object;Lghcjvm/rts/Info;I)I",
            "forceForApplyDirect(Lghcjvm/rts/Fiber;Lghcjvm/rts/Thunk;Lghcjvm/rts/Info;I)I",
            "forceDirectSingleEntrySlow(",
            "forceDirectUpdateSlow(",
            "forceApplySingleEntrySlow(",
            "forceApplyUpdateSlow(",
            "apply1W(Lghcjvm/rts/Fiber;J)I",
            "apply2WW(Lghcjvm/rts/Fiber;JJ)I",
            "installCaptures(Lghcjvm/rts/Fiber;)V",
            "wordCountOf(Lghcjvm/rts/Pap;)I",
            "refCountOf(Lghcjvm/rts/Pap;)I",
            "enterThenApplyWord(",
            "saveAndUnmount()V",
            "w42c-present-trampoline",
            "w42c-budget-trampoline",
            "w42c-trampoline-dispatches",
            "w42c-trampoline-no-runner",
            "w42c-se-runs",
            "w42c-update-runs",
            "w42c-hot-delegates-body",
            "w42c-apply-hot-no-runner",
            "-devirtualized",
            "-no-virtual-counts",
            "w42c-install-delegates-slow",
            "w42c-single-con",
            "w42c-update-con",
            "w42c-single-chain",
            "w42c-flat-saturation",
            "w42c-null-decline",
            "w42c-disturbed-decline",
            "w42c-measure-absent",
            "w42c-unknown-invokes-zero",
        ):
            self.assertIn(token, check, token)


class Pass3GatesIntact(unittest.TestCase):
    """Negative (-): the split was not bought by deleting gates or bodies."""

    def _hot(self) -> str:
        text = _read("Thunk.java")
        return text.split("public static int forceDirect(")[1].split(
            "private static int forceDirectBodySlow("
        )[0]

    def _trampoline(self) -> str:
        text = _read("Thunk.java")
        return text.split("private static int forceDirectBodySlow(")[1].split(
            "private static int forceDirectSingleEntrySlow("
        )[0]

    def test_hot_loop_keeps_gates(self) -> None:
        hot = self._hot()
        for token in (
            "tryEnterThunkDirect",
            "drainGateOpen",
            "leaveDirect",
            "forceDirectBodySlow",
        ):
            self.assertIn(token, hot, token)
        self.assertNotIn("runBodyBoundedContinue", hot)

    def test_trampoline_runs_no_bodies(self) -> None:
        cold = self._trampoline()
        self.assertIn("forceDirectSingleEntrySlow", cold)
        self.assertIn("forceDirectUpdateSlow", cold)
        self.assertNotIn("runBodyBoundedContinue", cold)

    def test_halves_run_bodies(self) -> None:
        text = _read("Thunk.java")
        se_half = text.split("private static int forceDirectSingleEntrySlow(")[1].split(
            "private static int forceDirectUpdateSlow("
        )[0]
        self.assertIn("runBodyBoundedContinue", se_half)
        update_half = text.split("private static int forceDirectUpdateSlow(")[1].split(
            "Note [W42 ApplyDirect Force Budget]"
        )[0]
        self.assertIn("runBodyBoundedContinue", update_half)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: the outlined regions dispatch only on closure/stack
        # shape, never on benchmark, symbol, or posture names.
        text = _read("Thunk.java")
        regions = (
            self._hot(),
            self._trampoline(),
            text.split("private static int forceDirectSingleEntrySlow(")[1].split(
                "private static int forceDirectUpdateSlow("
            )[0],
        )
        for region in regions:
            for token in ("nofib", "NoFib", "benchmark", "Benchmark", "getName()"):
                self.assertNotIn(token, region, token)


class Pass3LiveCheck(unittest.TestCase):
    """Live legs: run the Java triad plus neighboring checks."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.dirs = _classes_dirs()
        cls.java_ok = shutil.which(
            str(Path(str(JAVA_HOME)) / "bin" / "java") if JAVA_HOME else "java"
        )

    def _require_live(self) -> tuple[Path, Path]:
        if self.dirs is None or self.java_ok is None:
            self.skipTest(
                "live legs need a JDK plus built RTS classes "
                "(.build/jvm/rts + .build/jvm/rts-test); static legs above still ran"
            )
        assert self.dirs is not None
        return self.dirs

    def _assert_green(self, main: str, fast: bool) -> None:
        rts, tst = self._require_live()
        proc = _run_java_check(rts, tst, main, fast=fast)
        self.assertEqual(
            proc.returncode,
            0,
            f"{main} fast={fast}\nstdout:\n{proc.stdout}\nstderr:\n{proc.stderr}",
        )

    def test_hotpath_c2_budget_check_default(self) -> None:
        """ghcjvm.rts.Wave42HotPathC2BudgetCheck: budgets plus declines."""
        self._assert_green("ghcjvm.rts.Wave42HotPathC2BudgetCheck", fast=False)

    def test_hotpath_c2_budget_check_fast(self) -> None:
        """ghcjvm.rts.Wave42HotPathC2BudgetCheck: full semantics live."""
        self._assert_green("ghcjvm.rts.Wave42HotPathC2BudgetCheck", fast=True)

    def test_neighboring_checks_stay_green(self) -> None:
        rts, tst = self._require_live()
        for main, fast in (
            ("ghcjvm.rts.Wave42DirectForceBudgetCheck", False),
            ("ghcjvm.rts.Wave42DirectForceBudgetCheck", True),
            ("ghcjvm.rts.Wave42ApplyDirectForceBudgetCheck", False),
            ("ghcjvm.rts.Wave42ApplyDirectForceBudgetCheck", True),
            ("ghcjvm.rts.Wave42PapSaturationFastpathCheck", False),
            ("ghcjvm.rts.Wave42PapSaturationFastpathCheck", True),
            ("ghcjvm.rts.Wave42CapabilityInlineBudgetCheck", False),
            ("ghcjvm.rts.ThunkClaimReserveFailureCheck", False),
            ("ghcjvm.rts.Wave20ThunkOptimisticAndUnwindCheck", False),
        ):
            with self.subTest(check=main, fast=fast):
                proc = _run_java_check(rts, tst, main, fast=fast)
                self.assertEqual(
                    proc.returncode,
                    0,
                    f"{main} fast={fast}\nstdout:\n{proc.stdout}\nstderr:\n{proc.stderr}",
                )


if __name__ == "__main__":
    unittest.main()
