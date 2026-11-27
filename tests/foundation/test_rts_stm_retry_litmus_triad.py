# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 32 Slot 6A: RTS STM retry/orElse/catchSTM
contention and TSO wakeup litmus.

The Java check class under test is ``ghcjvm.rts.StmOrElseRetryLitmusCheck``:
it verifies, under contended schedules in BOTH default and ``fastRuntime``
modes with identical verdicts,

* deep nested ``orElse`` + partial ``retry``: left-branch writes roll back
  cleanly before the right branch runs, while a dual-``retry`` unions both
  branches' read sets into one parked watch group,
* multi-worker contended commit conflict retries (losers observe a conflict
  outcome and re-run; no lost updates) plus waking several blocked
  ``retry`` waiters with one commit to a watched ``TVar`` (INV-RTS-001),
* ``throwTo`` async deferral inside ``atomically``/``catchSTM`` respecting
  ``MaskFrame`` (masked-uninterruptible parks defer with the park intact;
  delivery after the unmask clears the watches) without committing partial
  transaction writes (INV-RTS-002),
* negative fail-closed/boundary invariants: an invalid outer-write after
  abort publishes nothing, STM primitives outside ``atomically#`` refuse
  loudly, an empty-read-set ``retry`` aborts instead of parking forever,
  and stale retry-waiter state never leaks a wake (INV-RTS-004).

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the Java check pins the exact pre-fix behaviours leg by
  leg (``sor:orelse-left-scratch-rolled-back``,
  ``sor:orelse-union-watch-count``, ``sor:conflict-stale-aborts``,
  ``sor:defer-masked-defers``/``delivers-after-unmask``,
  ``sor:neg-abort-publishes-nothing``,
  ``sor:neg-cancel-stale-refuses``); the static legs below pin those
  exact names, so any behavioural reproducer regression fails here first.
* positive (+): valid general, boundary, and real-schedule inputs pass
  end to end — nested orElse rollback plus dual-retry union resume,
  a stale-conflict/retry conservation pair, 1000 gated multi-worker
  increments with observed conflicts, a 4-waiter single-commit wake,
  masked deferral with an intact bank sum, catchSTM abort/merge, and the
  pooled-root retention census — all green live via
  ``ghcjvm.rts.StmOrElseRetryLitmusCheck`` in default and fastRuntime
  modes with identical ok counts.
* negative (-): invalid and adverse inputs refuse deterministically —
  masked-uninterruptible ``throwTo`` defers with the park intact, STM
  primitives outside ``atomically#`` raise ``IllegalStateException``
  without touching cells, aborted transactions publish nothing, an
  empty-read-set ``retry`` aborts with no park, a double
  ``cancelWatch`` on the same token refuses the second call, a commit
  after cancel posts no stale wake, and the suite pins zero
  benchmark-name special-casing and identical verdicts in both runtime
  modes.

The Java check class under test is ``ghcjvm.rts.StmOrElseRetryLitmusCheck``:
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
CHECK = "StmOrElseRetryLitmusCheck.java"
MAIN = "ghcjvm.rts.StmOrElseRetryLitmusCheck"

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    next(iter(sorted(Path("/nix/store").glob("*-temurin-bin-25*"))), Path("")),
)

BUILD_ROOT = Path(os.environ.get(
    "BUILD_ROOT", str(REPO_ROOT / ".build")))


def _read(name: str, base: Path = RTS_TEST) -> str:
    return (base / name).read_text(encoding="utf-8")


def _rts_dir() -> Path | None:
    for base in (BUILD_ROOT / "jvm", Path("/tmp/wo-sor-rts")):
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
        # Slot 6A must not modify the CAF black-hole stress or the JMM
        # safe-point litmus: this slice exercises STM read-only through
        # their public contracts and pins its own regression names.
        for name in ("RtsCafBlackholeStressCheck.java",
                     "JmmSafePointLitmusCheck.java"):
            self.assertNotIn("StmOrElseRetry", _read(name), name)
            self.assertNotIn("sor:", _read(name), name)

    def test_regression_legs_pinned(self) -> None:
        check = _read(CHECK)
        for token in (
            "sor:orelse-left-scratch-rolled-back",
            "sor:orelse-union-watch-count",
            "sor:orelse-resume-commits",
            "sor:conflict-stale-aborts",
            "sor:conflict-no-partial-publish",
            "sor:contended-sum-conserved",
            "sor:multiwake-ready-",
            "sor:defer-masked-defers",
            "sor:defer-delivers-after-unmask",
            "sor:catch-abort-no-partial-publish",
            "sor:neg-abort-publishes-nothing",
            "sor:neg-cancel-stale-refuses",
            "sor:neg-cancel-no-stale-wake",
        ):
            self.assertIn(token, check, token)

    def test_positive_legs_pinned(self) -> None:
        check = _read(CHECK)
        for token in (
            "sor:orelse-left-rollback-commits",
            "sor:orelse-resume-value",
            "sor:conflict-retry-lands",
            "sor:contended-saw-conflicts",
            "sor:multiwake-commit",
            "sor:defer-sum-intact",
            "sor:catch-child-published",
            "sor:mask-restored",
            "perWorker",
        ):
            self.assertIn(token, check, token)

    def test_negative_legs_pinned(self) -> None:
        check = _read(CHECK)
        for token in (
            "sor:neg-empty-retry-aborts",
            "sor:neg-empty-no-park",
            "sor:neg-read-outside-refuses",
            "sor:neg-write-outside-refuses",
            "sor:neg-doomed-aborts",
            "sor:neg-cancel-removes-once",
            "sor:pool-no-retained-refs",
            '"blocked"',
            '"delivered"',
            "IllegalStateException",
        ):
            self.assertIn(token, check, token)

    def test_no_mode_dependent_verdicts(self) -> None:
        # Identical verdicts in both modes: the fastRuntime property is
        # read once for the diagnostic banner only; no verdict branches
        # on the inline-continuation hint and no benchmark-name
        # special-casing exists.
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
        with tempfile.TemporaryDirectory(prefix="sor-retry-") as tmp:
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
        self.assertIn("stm-orelse-retry-litmus-cases ok", proc.stdout)
        oks = sum(1 for line in proc.stdout.splitlines()
                  if line.startswith("ok sor:"))
        self.assertGreater(oks, 60, f"too few ok legs: {oks}")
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
        for main in ("ghcjvm.rts.StmCheck", "ghcjvm.rts.StmMultiTVarRetryCheck"):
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
