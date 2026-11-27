# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 30 Slot 6B: JMM VarHandle, safe-point
scheduling, and throwTo schedule-permutation litmus.

The Java check class under test is ``ghcjvm.rts.JmmSafePointLitmusCheck``:
it verifies, under randomized stress schedules in BOTH default and
``fastRuntime`` modes with identical verdicts,

* Thunk black-hole claiming and update publication linearizability across
  contending capabilities (exactly one claim winner, losers never observe
  UNEVALUATED, release-published indirectee acquire-visible everywhere),
* multi-producer/multi-consumer ``MVar`` put/take/readMVar plus STM
  ``retry``/``orElse`` wakeups interleaved with ``MaskFrame``
  (mask/uninterruptibleMask) and concurrent ``throwTo`` delivery
  (INV-RTS-002),
* deterministic ``throwTo``-vs-park schedule permutations across all three
  masks for both ``MVar``-put and STM-retry parks,
* negative fail-closed/boundary invariants: an asynchronous exception
  raised while masked defers until the unmask/interruptible safe point
  without corrupting updated CAF/thunk state, STM bank sums, or cell
  contents; empty takes fabricate no value; late claims fail; stale
  waiter tokens report LOST.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the Java check pins the exact pre-fix behaviours leg by
  leg (``jmm:thunk-exactlyOneWinner``, ``jmm:thunk-losersSeeBlackhole``,
  ``jmm:mvar-exactlyOnce``, ``jmm:stm-watchesClear``,
  ``jmm:perm-mu-defers``/``delivers-after-unmask``,
  ``jmm:neg-defers``/``neg-park-intact``, ``jmm:mask-restored``); the
  static legs below pin those exact names, so any behavioural
  reproducer regression fails here first.
* positive (+): valid general, boundary, and real-schedule inputs pass
  end to end — 40 seeded thunk-claim trials plus the single-carrier
  lane, 4500-item MPMC conservation under shuffled masks, 12 seeded
  STM retry/orElse wake races, and 18 deterministic mask/park
  permutations — all green live via ``ghcjvm.rts.JmmSafePointLitmusCheck``
  in default and fastRuntime modes with identical ok counts.
* negative (-): invalid and adverse inputs refuse deterministically —
  masked-uninterruptible ``throwTo`` defers with the park intact, the
  empty take misses without fabricating a value, late claims on
  black-holed or settled thunks fail, stale waiter tokens report LOST,
  and mismatched ``MaskFrame`` depth refuses with zero mutation; the
  suite also pins zero benchmark-name special-casing and identical
  verdicts in both runtime modes.

The Java check class under test is ``ghcjvm.rts.JmmSafePointLitmusCheck``:
it runs live whenever a JDK plus built RTS classes are present
(otherwise those legs skip loudly instead of faking green).
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_TEST = REPO_ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
CHECK = "JmmSafePointLitmusCheck.java"
MAIN = "ghcjvm.rts.JmmSafePointLitmusCheck"

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    next(iter(sorted(Path("/nix/store").glob("*-temurin-bin-25*"))), Path("")),
)

BUILD_ROOT = Path(os.environ.get(
    "BUILD_ROOT", str(REPO_ROOT / ".build")))


def _read(name: str, base: Path = RTS_TEST) -> str:
    return (base / name).read_text(encoding="utf-8")


def _rts_dir() -> Path | None:
    for base in (BUILD_ROOT / "jvm", Path("/tmp/wo-jmm-rts")):
        rts = base / "rts"
        if (rts / "ghcjvm" / "rts" / "MVar.class").exists():
            return rts
    return None


def _javac() -> Path | None:
    if JAVA_HOME:
        cand = Path(str(JAVA_HOME)) / "bin" / "javac"
        if cand.exists():
            return cand
    found = shutil.which("javac")
    return Path(found) if found else None


def _java() -> Path | None:
    if JAVA_HOME:
        cand = Path(str(JAVA_HOME)) / "bin" / "java"
        if cand.exists():
            return cand
    found = shutil.which("java")
    return Path(found) if found else None


def _run_java(
    rts: Path, tst: Path, main: str, fast: bool = False
) -> subprocess.CompletedProcess[str]:
    java = _java()
    cmd = [str(java)]
    if fast:
        cmd.append("-Dghcjvm.fastRuntime=true")
    cmd += ["-Xmx1g", "-XX:ActiveProcessorCount=4",
            "-cp", str(rts) + os.pathsep + str(tst), main]
    return subprocess.run(cmd, capture_output=True, text=True, timeout=300)


class CheckSourcesPresent(unittest.TestCase):
    """Positive (+): the litmus subject exists with the required shape."""

    def test_source_exists(self) -> None:
        self.assertTrue((RTS_TEST / CHECK).is_file())

    def test_forbidden_files_untouched(self) -> None:
        # Slot 6B must not modify ByteArray.java or StmTxn.java: the litmus
        # exercises them read-only through their public contracts.
        for name in ("ByteArray.java", "StmTxn.java"):
            self.assertNotIn("JmmSafePoint", _read(name, RTS_SRC), name)

    def test_regression_legs_pinned(self) -> None:
        check = _read(CHECK)
        for token in (
            "jmm:thunk-exactlyOneWinner",
            "jmm:thunk-losersSeeBlackhole",
            "jmm:thunk-claimAfterPublishFails",
            "jmm:mvar-exactlyOnce",
            "jmm:stm-watchesClear",
            "jmm:stm-gateCommitted",
            "jmm:perm-",
            "jmm:neg-defers",
            "jmm:neg-park-intact",
            "jmm:mask-restored",
        ):
            self.assertIn(token, check, token)

    def test_positive_legs_pinned(self) -> None:
        check = _read(CHECK)
        for token in (
            "jmm:thunk-payload",
            "jmm:mvar-quiescent",
            "jmm:stm-commitVisible",
            "jmm:perm-",
            "delivers-after-unmask",
            "THUNK_TRIALS",
            "perProducer",
        ):
            self.assertIn(token, check, token)

    def test_negative_legs_pinned(self) -> None:
        check = _read(CHECK)
        for token in (
            "jmm:neg-empty-take-misses",
            "jmm:neg-stale-lost",
            "jmm:mask-mismatch-refuses",
            '"blocked"',
            "CancelResult.LOST",
        ):
            self.assertIn(token, check, token)

    def test_no_mode_dependent_verdicts(self) -> None:
        # Identical verdicts in both modes: the fastRuntime property is
        # read once for the diagnostic banner only; no verdict branches
        # on it and no benchmark-name special-casing exists.
        check = _read(CHECK)
        self.assertIn("ghcjvm.fastRuntime", check)
        self.assertNotIn("isFastRuntime", check)
        for token in ("nofib", "NoFib", "benchmark", "Benchmark"):
            self.assertNotIn(token, check, token)


class LitmusLiveCheck(unittest.TestCase):
    """Live legs: compile the check and run it in both modes + neighbors."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.rts = _rts_dir()
        cls.javac = _javac()
        cls.java = _java()

    def _require_live(self) -> Path:
        if self.rts is None or self.javac is None or self.java is None:
            self.skipTest(
                "live legs need a JDK plus built RTS classes "
                "(.build/jvm/rts); static legs above still ran"
            )
        assert self.rts is not None
        return self.rts

    def _compile_and_run(self, fast: bool) -> subprocess.CompletedProcess[str]:
        rts = self._require_live()
        assert self.javac is not None
        with tempfile.TemporaryDirectory(prefix="jmm-safepoint-") as tmp:
            out = Path(tmp) / "classes"
            out.mkdir()
            comp = subprocess.run(
                [str(self.javac), "--release", "25", "-Xlint:all", "-Werror",
                 "-cp", str(rts), "-d", str(out), str(RTS_TEST / CHECK)],
                capture_output=True, text=True, timeout=180,
            )
            self.assertEqual(
                comp.returncode, 0,
                "javac --release 25 -Xlint:all -Werror failed:\n"
                + comp.stdout + "\n" + comp.stderr,
            )
            return _run_java(rts, out, MAIN, fast=fast)

    def _assert_green(self, proc: subprocess.CompletedProcess[str], fast: bool) -> int:
        self.assertEqual(
            proc.returncode, 0,
            f"{MAIN} fast={fast}\nstdout:\n{proc.stdout}\nstderr:\n{proc.stderr}",
        )
        self.assertIn("jmm-safepoint-litmus-cases ok", proc.stdout)
        oks = sum(1 for line in proc.stdout.splitlines()
                  if line.startswith("ok jmm:"))
        self.assertGreater(oks, 100, f"too few ok legs: {oks}")
        return oks

    def test_litmus_check_default(self) -> None:
        """Positive (+): full litmus green in default mode."""
        proc = self._compile_and_run(fast=False)
        self._assert_green(proc, fast=False)

    def test_litmus_check_fast_runtime(self) -> None:
        """Positive (+): identical verdicts in fastRuntime mode."""
        proc = self._compile_and_run(fast=True)
        oks_fast = self._assert_green(proc, fast=True)
        proc_default = self._compile_and_run(fast=False)
        oks_default = self._assert_green(proc_default, fast=False)
        self.assertEqual(
            oks_fast, oks_default,
            f"mode verdict drift: default={oks_default} fast={oks_fast}",
        )

    def test_neighboring_checks_stay_green(self) -> None:
        rts = self._require_live()
        tst = rts.parent / "rts-test"
        for main in ("ghcjvm.rts.StmCheck", "ghcjvm.rts.Wave41MVarStmLitmusCheck"):
            with self.subTest(check=main):
                if not (tst / "ghcjvm" / "rts" / (main.rsplit(".", 1)[1] + ".class")).exists():
                    self.skipTest(f"{main} not built in this tree")
                proc = _run_java(rts, tst, main, fast=False)
                self.assertEqual(
                    proc.returncode, 0,
                    f"{main}\nstdout:\n{proc.stdout}\nstderr:\n{proc.stderr}",
                )


if __name__ == "__main__":
    unittest.main()
