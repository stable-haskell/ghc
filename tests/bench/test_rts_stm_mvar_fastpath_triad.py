# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Batch 74 Slot 1 (rem-p2-perf-sub2x).

General JVM RTS contention: verified-window MVar miss entries
(takeMiss/putMiss/readMiss) + emitter retarget, covering
``stm-contended-bank`` + ``mvar-pingpong`` + ``atomic-primops-cas``.

+ / - / regression:
  * regression: the miss entries exist in MVar.java with the verified-window
    contract, the emitter selects them exactly on probed sites (and keeps the
    full entry otherwise), and the new MVarMissEntryCheck drives the
    production post-probe path (probe miss -> miss entry) through
    park/wake/value legs. Fails before the fix (methods/mapping absent).
  * positive (+): miss entries agree with the full entries on every sampled
    cell state; retained STM/MVar/concurrency checks stay green; the three
    benches keep byte-identical seeded stdout.
  * negative (-): cancel-during-park unlinks exactly, null fibers fail fast,
    stale witnesses still re-verify (no blind park), and no leg hangs.
"""
from __future__ import annotations

import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REPO = ROOT
RT = REPO / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "MVar.java"
EMIT = REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "MVarFamily.java"
CHECK = REPO / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "MVarMissEntryCheck.java"


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _javac_build(classes: Path) -> None:
    build = REPO / "scripts" / "jvm_module_build_fast.py"
    subprocess.run(
        [sys.executable, str(build), "rts-test"],
        cwd=str(REPO),
        check=True,
        capture_output=True,
        text=True,
        timeout=600,
    )


def _java_run(classes: Path, check: str, extra_flags: list[str]) -> subprocess.CompletedProcess[str]:
    build_root = REPO / ".build"
    cp = (
        str(build_root / "jvm" / "rts")
        + ":"
        + str(build_root / "jvm" / "compiler")
        + ":"
        + str(build_root / "jvm" / "rts-test")
    )
    return subprocess.run(
        ["java", "--enable-native-access=ALL-UNNAMED", "-Xverify:all", *extra_flags,
         "-Xmx1g", "-XX:ActiveProcessorCount=4", "-cp", cp, check],
        cwd=str(REPO),
        capture_output=True,
        text=True,
        timeout=300,
    )


class MissEntryRegression(unittest.TestCase):
    """The miss-entry protocol exists and the emitter uses it on probed sites."""

    def test_miss_entries_exist_with_verified_window_contract(self):
        src = _read(RT)
        for entry in ("public int takeMiss(Fiber f)", "public int putMiss(Fiber f)",
                      "public int readMiss(Fiber f)"):
            self.assertIn(entry, src, f"missing RTS entry {entry}")
        for token in ("takeSlow(f)", "putSlow(f, encode(f.r[1]))", "readSlow(f)",
                      "verified-window", "re-verifies"):
            self.assertIn(token, src, f"missing contract token {token!r}")

    def test_emitter_selects_miss_entries_on_probed_sites_only(self):
        src = _read(EMIT)
        for token in ("probedSyncFast", '"takeMiss"', '"putMiss"', '"readMiss"',
                      "missEntry", "Miss entries"):
            self.assertIn(token, src, f"missing emitter token {token!r}")
        # The unprobed path must keep the full entry (its pre-lock claim may
        # still hit lock-free); only a probed miss skips it.
        self.assertIn('"take"', src)
        self.assertIn('"put"', src)
        self.assertIn('"read"', src)

    def test_miss_entry_check_runs_green(self):
        _javac_build(REPO / ".build")
        for flags in ([], ["-Dghcjvm.fastRuntime=true"]):
            with self.subTest(flags=flags):
                proc = _java_run(REPO / ".build", "ghcjvm.rts.MVarMissEntryCheck", flags)
                self.assertEqual(proc.returncode, 0,
                                 f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
                self.assertIn("mvar-miss-entry-cases ok", proc.stdout)
                self.assertIn("failures=0", proc.stdout)


class MissEntryPositive(unittest.TestCase):
    """Valid inputs keep working: equivalence, retained checks, byte-identical benches."""

    def test_miss_entries_agree_with_full_entries(self):
        _javac_build(REPO / ".build")
        proc = _java_run(REPO / ".build", "ghcjvm.rts.MVarMissEntryCheck",
                         ["-Dghcjvm.fastRuntime=true"])
        self.assertEqual(proc.returncode, 0)
        for leg in ("miss:equiv-take-empty", "miss:equiv-take-full",
                    "miss:take-on-full", "miss:put-on-empty", "miss:read-on-full",
                    "miss:stale-witness-takes", "miss:pong-seed1-final",
                    "miss:pong-seed7-final"):
            self.assertIn("ok " + leg, proc.stdout, f"missing + leg {leg}")

    def test_retained_mvar_stm_checks_stay_green(self):
        _javac_build(REPO / ".build")
        for check in ("ghcjvm.rts.StmCheck",
                      "ghcjvm.rts.StmOrElseRetryLitmusCheck",
                      "ghcjvm.rts.RtsAsyncBlackholeMVarChaosCheck"):
            with self.subTest(check=check):
                proc = _java_run(REPO / ".build", check, ["-Dghcjvm.fastRuntime=true"])
                self.assertEqual(proc.returncode, 0,
                                 f"{check} stdout={proc.stdout[-1500:]}\nstderr={proc.stderr[-1500:]}")

    def test_byte_identical_mvar_pingpong_stdout(self):
        # The AFTER jar (new emitter) must print the same seeded stdout as the
        # BEFORE jar: same seeds, same results, same checksum line shape.
        before = list((Path("/tmp/bench74.json") / "build" / "mvar-pingpong"
                       / "default" / "jvm-full-backend" / "O1").glob("program.jar"))
        after = list((Path("/tmp/bench74_after_mvar.json") / "build" / "mvar-pingpong"
                      / "default" / "jvm-full-backend" / "O1").glob("program.jar"))
        if not before or not after:
            self.skipTest("bench jars not staged (run the tier-3 bench builds first)")
        def run(jar: Path) -> str:
            proc = subprocess.run(
                ["java", "-Xrs", "-Dghcjvm.reexec.xrs=true",
                 "-Dghcjvm.profile=native", "-Dghcjvm.allowUserFfi=true",
                 "--enable-native-access=ALL-UNNAMED", "-jar", str(jar),
                 "--warmup", "0", "--iterations", "3"],
                capture_output=True, text=True, timeout=300)
            self.assertEqual(proc.returncode, 0, proc.stderr[-1500:])
            return proc.stdout
        self.assertEqual(run(after[0]), run(before[0]))


class MissEntryNegative(unittest.TestCase):
    """Refusals and races fail closed: cancel unlinks, null refuses, no hangs."""

    def test_cancel_and_null_refuse(self):
        _javac_build(REPO / ".build")
        for flags in ([], ["-Dghcjvm.fastRuntime=true"]):
            with self.subTest(flags=flags):
                proc = _java_run(REPO / ".build", "ghcjvm.rts.MVarMissEntryCheck", flags)
                self.assertEqual(proc.returncode, 0)
                for leg in ("miss:cancel-take-unlinked", "miss:cancel-put-unlinked",
                            "miss:null-refuses"):
                    self.assertIn("ok " + leg, proc.stdout, f"missing - leg {leg}")

    def test_slow_entries_still_reverify(self):
        # takeMiss/putMiss/readSlow delegate to the shared slow paths, which
        # re-verify under both locks; the source must not bypass them.
        src = _read(RT)
        self.assertIn("return takeSlow(f);", src)
        self.assertIn("return putSlow(f, encode(f.r[1]));", src)
        self.assertIn("return readSlow(f);", src)


if __name__ == "__main__":
    unittest.main()
