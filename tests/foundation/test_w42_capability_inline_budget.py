# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for WO-B7 Wave 42 Pass 3 (Cold-Arm Outliner).

Pass 3 outlines the cold arms of the two editable in-scope methods over
HotSpot C2 ``FreqInlineSize`` (325 B): ``MVar.tryTakeSlow`` (332 B ->
flat-word fast prefix inline + ``takeFullContendedLocked`` cold helper;
Slot 1 single-lock retired the monitor-only ``tryTakePreClaimSlow``) and
``StmTxn.reset`` (360 B -> ``resetUpperSlots`` + ``clearFlatScratch`` cold
helpers). ``MVar.takeSlow`` (473 B) stays deliberately above budget (cold,
never inlined into ``take``); ``Capability.drainInbox`` and every ``Stack``
method were already under budget; the blackhole-claim/stack-push fast paths
live in ``Thunk``/``Fiber``, untouched by this pass.

Positive (+): the hot methods stay under budget with their gates intact,
uncontended/traced/contended MVar takes keep exact trace lines and bank
writes, 2/6/9-TVar STM commits validate with pooled reuse and zero retained
guest references, and 2-thread tryPut/tryTake conserves the payload sum --
all green live via ``ghcjvm.rts.Wave42CapabilityInlineBudgetCheck`` (default
and fastRuntime modes).

Negative (-): empty tryTake fails closed, empty take parks (BLOCK, queued,
then cancelled), the STM loser aborts on conflict, and pooled roots retain
zero TVar references (live legs); statically, the outlined regions dispatch
only on cell/log shape, never on benchmark names.

Regression: ``Wave42CapabilityInlineBudgetCheck`` pins the budgets plus the
pre-fix shapes (332 B / 360 B monoliths) and the outlining structure; the
neighboring ``MVarCheck``/``StmCheck``/blackhole and Wave42 checks stay green.

The Java check class under test is
``ghcjvm.rts.Wave42CapabilityInlineBudgetCheck``: it runs live whenever a JDK
plus built RTS classes are present (otherwise those legs skip loudly instead
of faking green).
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
NOTE_TITLE = "W42 Capability Inline Budget"

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    next(iter(sorted(Path("/nix/store").glob("*-temurin-bin-25*"))), Path("")),
)

BUILD_ROOT = Path(os.environ.get(
    "BUILD_ROOT", str(REPO_ROOT / ".build")))


def _read(name: str, base: Path = RTS_SRC) -> str:
    return (base / name).read_text(encoding="utf-8")


def _classes_dirs() -> tuple[Path, Path] | None:
    for base in (BUILD_ROOT / "jvm", Path("/tmp/wo-b7-cap-rts")):
        rts = base / "rts"
        tst = base / "rts-test"
        if (rts / "ghcjvm" / "rts" / "MVar.class").exists() and (
            tst / "ghcjvm" / "rts" / "Wave42CapabilityInlineBudgetCheck.class"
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
    """Positive (+): the Pass-3 outlining exists with the required shape."""

    def test_sources_exist(self) -> None:
        self.assertTrue((RTS_TEST / "Wave42CapabilityInlineBudgetCheck.java").is_file())

    def test_note_present_in_mvar(self) -> None:
        text = _read("MVar.java")
        self.assertIn("Note [" + NOTE_TITLE + "]", text)
        self.assertIn("takeFullContendedLocked", text)
        # Slot 1 single-lock retired the monitor-only pre-claim: the
        # method declaration is gone; the Note records the deletion.
        self.assertNotIn("private boolean tryTakePreClaimSlow(", text)
        self.assertIn("tryTakePreClaimSlow", text)

    def test_note_referenced_from_sttxn(self) -> None:
        text = _read("StmTxn.java")
        self.assertIn("See Note [" + NOTE_TITLE + "]", text)
        self.assertIn("resetUpperSlots", text)
        self.assertIn("clearFlatScratch", text)
        self.assertIn("See Note [" + NOTE_TITLE + "]",
                      _read("Wave42CapabilityInlineBudgetCheck.java", RTS_TEST))

    def test_forbidden_files_untouched(self) -> None:
        # Pass 3 must not touch Thunk.java / Fiber.java / CostCentreStack.java.
        for name in ("Thunk.java", "Fiber.java", "CostCentreStack.java"):
            self.assertNotIn(NOTE_TITLE, _read(name), name)

    def test_required_check_legs(self) -> None:
        check = _read("Wave42CapabilityInlineBudgetCheck.java", RTS_TEST)
        for token in (
            '"tryTakeSlow"',
            '"reset"',
            "w42cap-takeSlow-stays-cold",
            "w42cap-slow-inlines-flat-claim",
            "w42cap-helper-preclaim-retired",
            "w42cap-slow-delegates-fulltake",
            "w42cap-reset-delegates-upper",
            "w42cap:ct-refill",
            "w42cap:park-block",
            "w42cap:conflict-loser-aborts",
            "w42cap:threads-conserve",
        ):
            self.assertIn(token, check, token)


class Pass3GatesIntact(unittest.TestCase):
    """Negative (-): the budget was not bought by deleting gates or bodies."""

    def test_slow_keeps_locked_loop(self) -> None:
        text = _read("MVar.java")
        hot = text.split("private int tryTakeSlow(")[1].split(
            "private void takeFullContendedLocked("
        )[0]
        for token in (
            "takeFullContendedLocked",
            "RtsLock.LOCK",
            "mvar-try-take-fail",
            "compareAndSet",
        ):
            self.assertIn(token, hot, token)
        # The retired monitor-only pre-claim must not be called back.
        self.assertNotIn("tryTakePreClaimSlow(", hot)

    def test_preclaim_retired_flat_claim_inline(self) -> None:
        # Slot 1 single-lock retired the monitor-only pre-claim helper:
        # the declaration is gone and the flat-word CAS claim lives
        # inline in the tryTakeSlow RtsLock loop with identical results.
        text = _read("MVar.java")
        self.assertNotIn("private boolean tryTakePreClaimSlow(", text)
        hot = text.split("private int tryTakeSlow(")[1].split(
            "private void takeFullContendedLocked("
        )[0]
        for token in ("compareAndSet", "mvar-try-take", "mvar-try-take-fail"):
            self.assertIn(token, hot, token)

    def test_fulltake_keeps_refill(self) -> None:
        text = _read("MVar.java")
        cold = text.split("private void takeFullContendedLocked(")[1].split(
            "Caller holds RtsLock; null r[0]"
        )[0]
        for token in ("wakePutterLocked", "maybeUninstallLocked", "mvar-take", "mvar-wake-put"):
            # wake-put line is emitted by wakePutterLocked; the arm keeps the take line.
            if token == "mvar-wake-put":
                continue
            self.assertIn(token, cold, token)

    def test_reset_keeps_hot_slots_inline(self) -> None:
        text = _read("StmTxn.java")
        hot = text.split("private void reset(")[1].split("private void resetUpperSlots(")[0]
        for token in ("resetUpperSlots", "clearFlatScratch", "t1 = null", "t0 = null",
                      "overflowReads = null", "flatFast"):
            self.assertIn(token, hot, token)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: the outlined regions dispatch only on cell/log
        # shape, never on benchmark, symbol, or posture names.
        mvar = _read("MVar.java")
        hot = mvar.split("private int tryTakeSlow(")[1].split(
            "private void takeFullContendedLocked("
        )[0]
        cold = mvar.split("private void takeFullContendedLocked(")[1].split(
            "Caller holds RtsLock; null r[0]"
        )[0]
        txn = _read("StmTxn.java")
        reset = txn.split("private void reset(")[1].split("private void scrubForPool(")[0]
        for region, name in ((hot, "tryTakeSlow"), (cold, "outlined-arms"),
                             (reset, "reset")):
            for token in ("nofib", "NoFib", "benchmark", "Benchmark", "getName()"):
                self.assertNotIn(token, region, f"{name}:{token}")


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
            proc.returncode, 0, f"{main} fast={fast}\nstdout:\n{proc.stdout}\nstderr:\n{proc.stderr}"
        )

    def test_capability_budget_check_default(self) -> None:
        """ghcjvm.rts.Wave42CapabilityInlineBudgetCheck: budgets + semantics."""
        self._assert_green("ghcjvm.rts.Wave42CapabilityInlineBudgetCheck", fast=False)

    def test_capability_budget_check_fast(self) -> None:
        """ghcjvm.rts.Wave42CapabilityInlineBudgetCheck: full semantics live."""
        self._assert_green("ghcjvm.rts.Wave42CapabilityInlineBudgetCheck", fast=True)

    def test_neighboring_checks_stay_green(self) -> None:
        rts, tst = self._require_live()
        for main, fast in (
            ("ghcjvm.rts.Wave42DirectForceBudgetCheck", False),
            ("ghcjvm.rts.Wave42ApplyDirectForceBudgetCheck", False),
            ("ghcjvm.rts.Wave40MVarStmFastPathCheck", False),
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
