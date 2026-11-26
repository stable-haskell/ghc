# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for WO-W42-HOTSPOT-PHASE2 Pass 2 (Wave 42 Size follow-up),
Pass 5 re-fused (W42 regression repair).

Pass 1 outlined the two body-running arms of ``Thunk.forceForApplyDirect``
under HotSpot C2 ``FreqInlineSize`` (325 B). Pass 2 does the same for the two
remaining warm methods over budget: the Wave-32A case-scrutinee sibling
``Thunk.forceDirect`` (816 B -> ``forceDirectBodySlow`` cold helper, 311 B
hot) and the dispatch-turn detach ``Fiber.saveAndUnmount`` (356 B ->
``saveUnmountOverflowBanks`` cold helper, 285 B hot). ``Capability``,
``Stack``, and the message/TSO carriers were already under budget; the other
over-budget methods (``enterForCaseReturnSlow``, ``parkWaiter``, unwind
walks, debug snapshots, async paths) are cold-by-design slow lanes.
Pass 3 split the fused helper into a trampoline plus per-arm halves, but the
darwin-4 6-SHA warm bisect proved the split regressed C2 on hot
updating-thunk loops (bytestring-builder-binary +22.6%,
stm-contended-bank +56.9%). Pass 5 re-fuses the helper: it stays over
``FreqInlineSize`` by design (cold, never inlined) while ``forceDirect``
stays compact (~311 B).

Positive (+): the hot methods stay under budget with their gates intact,
settled/chain/SingleEntry/updating shapes still force synchronously, and the
mount/save/unmount round trip banks exact extents -- all green live via
``ghcjvm.rts.Wave42DirectForceBudgetCheck`` (default and fastRuntime modes),
with neighboring claim/unwind/apply checks green.

Negative (-): fuel/drain/refusal gates still decline without taking the
direct grant, BLOCK/RAISE/disturbed paths propagate with exact
grant/stack discipline, reserve failure reverts the blackhole, pre-blackholed
contention plus claim races fail closed deterministically (live legs), the
Pass 3 split halves measure absent (fail closed, never silently re-split),
and statically the hot loop runs no body and copies no banks.

Regression: ``Wave42DirectForceBudgetCheck`` (fused ``w42b-body-runs`` +
``w42b-budget-fused-cold`` + ``w42b-no-split-*`` + ``w42e-se-single-test``
pins, failing-first on the Pass 3 split shape) plus the neighboring
``Wave42ApplyDirectForceBudgetCheck`` (shares the FORCE_CHAIN signal and the
claim discipline), ``ThunkClaimReserveFailureCheck`` (claim/reserve paths),
and ``Wave20ThunkOptimisticAndUnwindCheck`` (unwind paths) stay green.

The Java check class under test is ``ghcjvm.rts.Wave42DirectForceBudgetCheck``:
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
            tst / "ghcjvm" / "rts" / "Wave42DirectForceBudgetCheck.class"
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


class Pass2SourcesPresent(unittest.TestCase):
    """Positive (+): the Pass-2 outlining exists with the required shape."""

    def test_sources_exist(self) -> None:
        self.assertTrue((RTS_TEST / "Wave42DirectForceBudgetCheck.java").is_file())

    def test_note_extended_with_pass2(self) -> None:
        text = _read("Thunk.java")
        self.assertIn("Note [" + NOTE_TITLE + "]", text)
        self.assertIn("Pass 2", text)
        self.assertIn("Pass 5", text)
        self.assertIn("forceDirectBodySlow", text)

    def test_see_note_references(self) -> None:
        self.assertIn("See Note [" + NOTE_TITLE + "]", _read("Thunk.java"))
        self.assertIn("See Note [" + NOTE_TITLE + "]", _read("Fiber.java"))
        self.assertIn(
            "See Note [" + NOTE_TITLE + "]",
            _read("Wave42DirectForceBudgetCheck.java", RTS_TEST),
        )

    def test_required_members(self) -> None:
        thunk = _read("Thunk.java")
        for token in (
            "forceDirectBodySlow",
            "FORCE_CHAIN",
            "forceApplySingleEntrySlow",
            "forceApplyUpdateSlow",
        ):
            # Pass 5 (regression repair) re-fuses the forceDirect helper into
            # one cold body (Pass 2 shape, Pass 4 fold kept); the Pass 3
            # split halves must stay absent (negative: fail closed on return).
            self.assertIn(token, thunk, token)
        for token in (
            "forceDirectSingleEntrySlow",
            "forceDirectUpdateSlow",
        ):
            self.assertNotIn(token, thunk, token)
        fiber = _read("Fiber.java")
        for token in (
            "saveUnmountOverflowBanks",
            "saveAndUnmount",
        ):
            self.assertIn(token, fiber, token)
        check = _read("Wave42DirectForceBudgetCheck.java", RTS_TEST)
        for token in (
            "w42b-budget-hot",
            "w42b-budget-fused-cold",
            "w42b-no-split-se",
            "w42b-no-split-update",
            "w42b-hot-no-runner",
            '"w42b-body-runs"',
            "w42b-fused-se-dispatch",
            "w42b-fused-se-fold",
            "w42e-se-single-test",
            "w42b-unmount-no-copy",
            "w42b-settled-con",
            "w42b-single-chain",
            "w42b-update-con",
            "w42b-fuel-gate",
            "w42b-reserve-fail",
            "w42b-race-live-once",
            "w42b-unmount-wide",
        ):
            self.assertIn(token, check, token)


class Pass2GatesIntact(unittest.TestCase):
    """Negative (-): the budget was not bought by deleting gates or bodies."""

    def test_hot_loop_keeps_gates(self) -> None:
        text = _read("Thunk.java")
        hot = text.split("public static int forceDirect(")[1].split(
            "private static int forceDirectBodySlow("
        )[0]
        for token in (
            "tryEnterThunkDirect",
            "drainGateOpen",
            "leaveDirect",
            "forceDirectBodySlow",
        ):
            self.assertIn(token, hot, token)
        self.assertNotIn("runBodyBoundedContinue", hot)

    def test_cold_helper_runs_bodies(self) -> None:
        # Pass 5 (regression repair): forceDirectBodySlow is a single fused
        # cold helper; both arms (SingleEntry dispatch + updating claim/run)
        # live inside it and it runs the bodies. The Pass 3 split halves must
        # stay absent (negative: fail closed on return).
        text = _read("Thunk.java")
        fused = text.split("private static int forceDirectBodySlow(")[1].split(
            "/*\n   * Note [W42 ApplyDirect Force Budget]"
        )[0]
        self.assertIn("runBodyBoundedContinue", fused)
        self.assertIn("SingleEntry", fused)
        self.assertIn("FORCE_CHAIN", fused)
        self.assertNotIn("forceDirectSingleEntrySlow", fused)
        self.assertNotIn("private static int forceDirectUpdateSlow(", text)

    def test_unmount_keeps_detach(self) -> None:
        text = _read("Fiber.java")
        hot = text.split("void saveAndUnmount() {")[1].split(
            "Wave 29P v2: record a foreign inbox post"
        )[0]
        for token in (
            "saveUnmountOverflowBanks",
            "refreshPollFlags",
            "UNMOUNTED_W",
            "UNMOUNTED_R",
            "mountedCap = null",
        ):
            self.assertIn(token, hot, token)
        code_only = "\n".join(
            line.split("//")[0] for line in hot.splitlines()
        )
        self.assertNotIn("arraycopy", code_only)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: the outlined regions dispatch only on closure/stack
        # shape, never on benchmark, symbol, or posture names.
        thunk = _read("Thunk.java")
        hot = thunk.split("public static int forceDirect(")[1].split(
            "private static int forceDirectBodySlow("
        )[0]
        cold = thunk.split("private static int forceDirectBodySlow(")[1].split(
            "Note [W42 ApplyDirect Force Budget]"
        )[0]
        fiber = _read("Fiber.java")
        unmount = fiber.split("void saveAndUnmount() {")[1].split(
            "Wave 29P v2: record a foreign inbox post"
        )[0]
        for region, name in ((hot, "forceDirect"), (cold, "forceDirectBodySlow"),
                             (unmount, "saveAndUnmount")):
            for token in ("nofib", "NoFib", "benchmark", "Benchmark", "getName()"):
                self.assertNotIn(token, region, f"{name}:{token}")


class Pass2LiveCheck(unittest.TestCase):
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

    def test_direct_force_budget_check_default(self) -> None:
        """ghcjvm.rts.Wave42DirectForceBudgetCheck: budgets + declines."""
        self._assert_green("ghcjvm.rts.Wave42DirectForceBudgetCheck", fast=False)

    def test_direct_force_budget_check_fast(self) -> None:
        """ghcjvm.rts.Wave42DirectForceBudgetCheck: full semantics live."""
        self._assert_green("ghcjvm.rts.Wave42DirectForceBudgetCheck", fast=True)

    def test_neighboring_checks_stay_green(self) -> None:
        rts, tst = self._require_live()
        for main, fast in (
            ("ghcjvm.rts.Wave42ApplyDirectForceBudgetCheck", False),
            ("ghcjvm.rts.Wave42ApplyDirectForceBudgetCheck", True),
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
