# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for lane rts-tvar-counters-jmm: TVar/StmRetryGroup/
WaitEdge/RtsCounters/RtsLock JMM audit.

The Java check class under test is ``ghcjvm.rts.TVarCountersJmmCheck``: a
deep, deterministic audit of the contract now canonically documented as
Note [TVar Commit-to-Wake Lock Order and Watcher Census] in ``TVar.java``
(the audit found the production orderings sound; the genuine defect was the
missing canonical Note plus missing cross-file references, now repaired):

* the ``commitLock -> RtsLock -> edge`` acquisition order (never reversed;
  ``StmRetryGroup`` takes only ``RtsLock`` reentrantly, ``WaitEdge``
  settles lock-free or already under ``RtsLock``),
* the VarHandle barrier table (payload-before-version release publication,
  acquire triples with a bounded optimistic prefix plus ``commitLock``
  fallback, volatile watcher census, exactly-once CAS edge settlement),
* fail-closed bounds (bounded snapshot retries, single-removal
  ``cancelWatch`` with ``false`` on stale/double cancels, unique
  ``lockOrderId``, ``RtsCounters`` ``"true"``-only gate failing closed to
  disabled).

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the Note title plus its four cross-file ``See Note``
  references are present now and absent on the pre-change tree (the
  ``test_note_absent_before_change`` leg resolves the pre-change parent via
  ``git log --reverse --format=%P -S <marker>`` without ``-n 1``, falling
  back to ``HEAD`` while uncommitted); the pinned ``tcj:`` leg names below
  fail first if any audited behavior regresses.
* positive (+): valid general, boundary, and real-schedule inputs pass end
  to end — grouped two-TVar parks wake exactly once with a pruned census,
  re-park generations wake exactly once, unwatched locked applies need no
  deferred list, snapshot pairs track the version sequence, one-shot seam
  hooks stay coherent, enabled counters attribute root starts and flat
  commits, and a bounded 4x250 conservation hammer conserves every update
  with no stall — all green live via ``TVarCountersJmmCheck`` in default
  and fastRuntime modes with identical verdicts.
* negative (-): invalid and adverse inputs refuse deterministically — double
  and unknown-token cancels return ``false`` without dirtying the census, a
  cancelled park commits with no stale wake and no residue, edge and group
  claim/cancel races resolve exactly once, null group construction raises,
  disabled counters stay silent and all-zero, and the suite carries zero
  benchmark-name special-casing with identical verdicts in both modes.

The Java check class under test is ``ghcjvm.rts.TVarCountersJmmCheck``:
it runs live whenever a JDK plus built RTS classes are present
(otherwise those legs skip loudly instead of faking green).
"""

from __future__ import annotations

import json
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_TEST = REPO_ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
CHECK = "TVarCountersJmmCheck.java"
MAIN = "ghcjvm.rts.TVarCountersJmmCheck"
NOTE_TITLE = "TVar Commit-to-Wake Lock Order and Watcher Census"
NOTE_FILE = "TVar.java"
NOTE_SEE_FILES = (
    "StmRetryGroup.java",
    "WaitEdge.java",
    "RtsCounters.java",
    "RtsLock.java",
)
# Files this lane must never modify (behavioral owners live elsewhere).
FORBIDDEN = (
    "StmTxn.java",
    "AtomicallyFrame.java",
    "CatchStmFrame.java",
    "StmCatchOps.java",
    "Fiber.java",
    "Scheduler.java",
    "MaskFrame.java",
    "UnderflowFrame.java",
    "MVar.java",
    "Thunk.java",
    "Loader.java",
    "Linker.java",
    "Dispatcher.java",
    "Pap.java",
    "Closure.java",
    "ApplyBootstrap.java",
    "CatchFrame.java",
    "MessageThrowTo.java",
    "ThrowToBlocker.java",
    "ThrowToWaitIndex.java",
    "HsException.java",
    "HaskellRuntimeException.java",
    "Weak.java",
    "StableTable.java",
)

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
    rts: Path, tst: Path, main: str, extra: list[str] | None = None,
) -> subprocess.CompletedProcess[str]:
    java = _java()
    cmd = [str(java)]
    if extra:
        cmd += extra
    cmd += ["-Xmx1g", "-XX:ActiveProcessorCount=4",
            "-cp", str(rts) + os.pathsep + str(tst), main]
    return subprocess.run(cmd, capture_output=True, text=True, timeout=300)


def _note_parent_commit() -> str | None:
    """Pre-change parent via ``git log --reverse --format=%P -S`` (no -n 1).

    Returns the parent commit of the earliest commit introducing the Note
    marker, or ``None`` when the marker is uncommitted (callers fall back to
    ``HEAD``).
    """
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%P", "-S", NOTE_TITLE,
         "--", f"jvm/rts/src/ghcjvm/rts/{NOTE_FILE}"],
        capture_output=True, text=True, cwd=REPO_ROOT, timeout=60,
    )
    for line in proc.stdout.splitlines():
        if line.strip():
            parents = line.split()
            return parents[0] if parents else None
    return None


def _show_at(rev: str, rel: str) -> str | None:
    proc = subprocess.run(
        ["git", "show", f"{rev}:{rel}"],
        capture_output=True, text=True, cwd=REPO_ROOT, timeout=60,
    )
    if proc.returncode != 0:
        return None
    return proc.stdout


class CheckSourcesPresent(unittest.TestCase):
    """Static legs: the Note repair and the check exist with pinned shape."""

    def test_check_source_exists(self) -> None:
        self.assertTrue((RTS_TEST / CHECK).is_file())

    def test_note_defined_once(self) -> None:
        body = _read(NOTE_FILE, base=RTS_SRC)
        self.assertEqual(body.count(f"Note [{NOTE_TITLE}]"), 1)

    def test_note_cross_references(self) -> None:
        for name in NOTE_SEE_FILES:
            with self.subTest(target=name):
                self.assertIn(f"See Note [{NOTE_TITLE}]", _read(name, base=RTS_SRC))

    def test_note_absent_before_change(self) -> None:
        """Regression: the Note is new — absent on the pre-change tree."""
        parent = _note_parent_commit()
        baseline = _show_at(parent, f"jvm/rts/src/ghcjvm/rts/{NOTE_FILE}") \
            if parent else _show_at("HEAD", f"jvm/rts/src/ghcjvm/rts/{NOTE_FILE}")
        self.assertIsNotNone(baseline, "no pre-change baseline resolvable")
        assert baseline is not None
        self.assertNotIn(NOTE_TITLE, baseline)

    def test_forbidden_files_untouched(self) -> None:
        # This lane owns only TVar/StmRetryGroup/WaitEdge/RtsCounters/
        # RtsLock plus rts-test/foundation additions: the behavioral owners
        # must carry neither the new check nor its leg markers.
        for name in FORBIDDEN:
            with self.subTest(target=name):
                body = _read(name, base=RTS_SRC)
                self.assertNotIn("TVarCountersJmm", body, name)
                self.assertNotIn("tcj:", body, name)

    def test_regression_legs_pinned(self) -> None:
        check = _read(CHECK)
        for token in (
            "tcj:census-fresh-empty",
            "tcj:census-watch-visible",
            "tcj:cancel-once-true",
            "tcj:cancel-twice-false",
            "tcj:cancel-unknown-false",
            "tcj:edge-awake-once",
            "tcj:edge-cancel-once",
            "tcj:edge-underlock-awake",
            "tcj:group-claim-once",
            "tcj:group-cancel-first",
            "tcj:group-null-fiber-npe",
            "tcj:park-commit",
            "tcj:park-one-wake",
            "tcj:cancel-no-stale-wake",
            "tcj:unwatched-pair-coherent",
            "tcj:snapshot-seq-version",
            "tcj:seam-pair-coherent",
            "tcj:counters-keys-ordered",
            "tcj:counters-gate-consistent",
        ):
            self.assertIn(token, check, token)

    def test_positive_legs_pinned(self) -> None:
        check = _read(CHECK)
        for token in (
            "tcj:park-ready",
            "tcj:park-census-clean",
            "tcj:park-edges-pruned",
            "tcj:repark-one-wake",
            "tcj:repark-ready-clean",
            "tcj:counters-root-bumped",
            "tcj:counters-flat-bumped",
            "tcj:contended-sum-conserved",
            "tcj:contended-no-stall",
            "perWorker",
        ):
            self.assertIn(token, check, token)

    def test_negative_legs_pinned(self) -> None:
        check = _read(CHECK)
        for token in (
            "tcj:cancel-twice-false",
            "tcj:cancel-unknown-false",
            "tcj:edge-awake-after-cancel-false",
            "tcj:edge-cancel-after-awake-false",
            "tcj:group-claim-after-cancel-false",
            "tcj:group-cancel-after-claim-false",
            "tcj:group-null-canonical-npe",
            "tcj:cancel-no-stale-wake",
            "tcj:counters-disabled-silent",
            "NullPointerException",
        ):
            self.assertIn(token, check, token)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: no benchmark, symbol, or constant special-casing.
        check = _read(CHECK)
        for token in ("nofib", "NoFib", "benchmark", "Benchmark"):
            self.assertNotIn(token, check, token)


class JmmLiveCheck(unittest.TestCase):
    """Live legs: strict-compile the check and run it in every mode."""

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

    def _compile_and_run(self, extra: list[str] | None = None
                         ) -> subprocess.CompletedProcess[str]:
        rts = self._require_live()
        assert self.javac is not None
        with tempfile.TemporaryDirectory(prefix="tcj-") as tmp:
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
            return _run_java(rts, out, MAIN, extra=extra)

    def _assert_green(self, proc: subprocess.CompletedProcess[str]) -> int:
        self.assertEqual(
            proc.returncode, 0,
            f"{MAIN}\nstdout:\n{proc.stdout}\nstderr:\n{proc.stderr}",
        )
        self.assertIn("tvar-counters-jmm-cases ok", proc.stdout)
        oks = sum(1 for line in proc.stdout.splitlines()
                  if line.startswith("ok tcj:"))
        self.assertGreaterEqual(oks, 55, f"too few ok legs: {oks}")
        return oks

    @staticmethod
    def _json_lines(proc: subprocess.CompletedProcess[str]) -> list[dict]:
        out = []
        for line in proc.stdout.splitlines():
            if line.startswith("tcj:counters-json "):
                out.append(json.loads(line.split(" ", 1)[1]))
        return out

    def test_check_default(self) -> None:
        """Positive (+): full audit green in default mode."""
        proc = self._compile_and_run()
        self._assert_green(proc)

    def test_check_fast_runtime(self) -> None:
        """Positive (+): identical verdicts in fastRuntime mode."""
        fast = ["-Dghcjvm.fastRuntime=true", "-Dghcjvm.rts.fastRuntime=true"]
        oks_fast = self._assert_green(self._compile_and_run(extra=fast))
        oks_default = self._assert_green(self._compile_and_run())
        self.assertEqual(
            oks_fast, oks_default,
            f"mode verdict drift: default={oks_default} fast={oks_fast}",
        )

    def test_counters_fail_closed_disabled(self) -> None:
        """Negative (-): without the opt-in the gate stays silent at zero."""
        proc = self._compile_and_run()
        self._assert_green(proc)
        self.assertNotIn("rts.counters ", proc.stdout)
        payloads = self._json_lines(proc)
        self.assertTrue(payloads, "no tcj:counters-json line emitted")
        for payload in payloads:
            with self.subTest(payload=payload):
                self.assertEqual(len(payload), 20)
                self.assertTrue(all(v == 0 for v in payload.values()),
                                str(payload))

    def test_counters_attribute_when_enabled(self) -> None:
        """Positive (+): with the opt-in, root starts/flat commits move."""
        enabled = ["-Dghcjvm.rts.counters=true"]
        proc = self._compile_and_run(extra=enabled)
        oks = self._assert_green(proc)
        oks_default = self._assert_green(self._compile_and_run())
        self.assertEqual(oks, oks_default + 2,
                         f"enabled leg delta drift: {oks_default} -> {oks}")
        payloads = self._json_lines(proc)
        self.assertTrue(payloads, "no tcj:counters-json line emitted")
        last = payloads[-1]
        self.assertEqual(last["stmRootStarted"], 1, str(last))
        self.assertEqual(last["stmFlatCommit"], 1, str(last))

    def test_neighboring_checks_stay_green(self) -> None:
        rts = self._require_live()
        tst = rts.parent / "rts-test"
        for main in ("ghcjvm.rts.StmMultiTVarRetryCheck", "ghcjvm.rts.StmCheck"):
            with self.subTest(check=main):
                if not (tst / "ghcjvm" / "rts" / (main.rsplit(".", 1)[1] + ".class")).exists():
                    self.skipTest(f"{main} not built in this tree")
                proc = _run_java(rts, tst, main)
                self.assertEqual(
                    proc.returncode, 0,
                    f"{main}\nstdout:\n{proc.stdout}\nstderr:\n{proc.stderr}",
                )


if __name__ == "__main__":
    unittest.main()
